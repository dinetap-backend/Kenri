package engine

import (
	"fmt"
	"sort"
	"strconv"
	"strings"
)

const maxFuel = 1000

type k3Val struct {
	known bool
	val   any
	deps  map[string]struct{}
}

func unknownVal(deps ...map[string]struct{}) k3Val {
	merged := make(map[string]struct{})
	for _, d := range deps {
		for k := range d {
			merged[k] = struct{}{}
		}
	}
	return k3Val{known: false, deps: merged}
}

func knownVal(v any, used ...map[string]struct{}) k3Val {
	merged := make(map[string]struct{})
	for _, u := range used {
		for k := range u {
			merged[k] = struct{}{}
		}
	}
	return k3Val{known: true, val: v, deps: merged}
}

type evalCtx struct {
	env     map[string]any
	derived map[string]*exprNode
	fuel    int
}

func (c *evalCtx) eval(n *exprNode) (k3Val, error) {
	c.fuel++
	if c.fuel > maxFuel {
		return k3Val{}, fmt.Errorf("evaluation fuel exceeded (%d)", maxFuel)
	}
	switch n.kind {
	case nodeLit:
		return knownVal(n.val), nil
	case nodeIdent:
		name := n.val.(string)
		if v, ok := c.env[name]; ok {
			return knownVal(v, map[string]struct{}{name: {}}), nil
		}
		if dNode, ok := c.derived[name]; ok {
			return c.eval(dNode)
		}
		return unknownVal(map[string]struct{}{name: {}}), nil
	case nodeList:
		out := make([]any, 0, len(n.args))
		used := make(map[string]struct{})
		for _, a := range n.args {
			v, err := c.eval(a)
			if err != nil {
				return k3Val{}, err
			}
			if !v.known {
				return unknownVal(v.deps), nil
			}
			for k := range v.deps {
				used[k] = struct{}{}
			}
			out = append(out, v.val)
		}
		return knownVal(out, used), nil
	case nodeUnary:
		v, err := c.eval(n.left)
		if err != nil {
			return k3Val{}, err
		}
		if !v.known {
			return unknownVal(v.deps), nil
		}
		b, ok := v.val.(bool)
		if !ok {
			return k3Val{}, fmt.Errorf("not expects bool")
		}
		return knownVal(!b, v.deps), nil
	case nodeBinary:
		return c.evalBinary(n)
	case nodeCall:
		return c.evalCall(n)
	default:
		return k3Val{}, fmt.Errorf("unknown AST node")
	}
}

func (c *evalCtx) evalBinary(n *exprNode) (k3Val, error) {
	// Kleene K3 short-circuiting for and/or.
	if n.op == "and" || n.op == "or" {
		lv, err := c.eval(n.left)
		if err != nil {
			return k3Val{}, err
		}
		if lv.known {
			lb, ok := lv.val.(bool)
			if !ok {
				return k3Val{}, fmt.Errorf("%s expects bool", n.op)
			}
			if n.op == "and" && !lb {
				return knownVal(false, lv.deps), nil
			}
			if n.op == "or" && lb {
				return knownVal(true, lv.deps), nil
			}
		}
		rv, err := c.eval(n.right)
		if err != nil {
			return k3Val{}, err
		}
		if rv.known {
			rb, ok := rv.val.(bool)
			if !ok {
				return k3Val{}, fmt.Errorf("%s expects bool", n.op)
			}
			if n.op == "and" && !rb {
				return knownVal(false, rv.deps), nil
			}
			if n.op == "or" && rb {
				return knownVal(true, rv.deps), nil
			}
			if lv.known {
				return knownVal(rb, lv.deps, rv.deps), nil
			}
			return lv, nil
		}
		if lv.known {
			return rv, nil
		}
		return unknownVal(lv.deps, rv.deps), nil
	}

	lv, err := c.eval(n.left)
	if err != nil {
		return k3Val{}, err
	}
	rv, err := c.eval(n.right)
	if err != nil {
		return k3Val{}, err
	}
	if !lv.known || !rv.known {
		missing := make(map[string]struct{})
		if !lv.known {
			for k := range lv.deps {
				missing[k] = struct{}{}
			}
		}
		if !rv.known {
			for k := range rv.deps {
				missing[k] = struct{}{}
			}
		}
		return unknownVal(missing), nil
	}

	switch n.op {
	case "+", "-", "*", "/":
		li, lok := toInt64(lv.val)
		ri, rok := toInt64(rv.val)
		if !lok || !rok {
			return k3Val{}, fmt.Errorf("arithmetic %s requires numbers", n.op)
		}
		switch n.op {
		case "+":
			return knownVal(li+ri, lv.deps, rv.deps), nil
		case "-":
			return knownVal(li-ri, lv.deps, rv.deps), nil
		case "*":
			return knownVal(li*ri, lv.deps, rv.deps), nil
		case "/":
			if ri == 0 {
				return k3Val{}, fmt.Errorf("division by zero")
			}
			return knownVal(li/ri, lv.deps, rv.deps), nil
		}
	case "==", "!=", "<", "<=", ">", ">=":
		cmp, ok := compareValues(lv.val, rv.val)
		if !ok {
			return k3Val{}, fmt.Errorf("cannot compare values with %s", n.op)
		}
		var res bool
		switch n.op {
		case "==":
			res = cmp == 0
		case "!=":
			res = cmp != 0
		case "<":
			res = cmp < 0
		case "<=":
			res = cmp <= 0
		case ">":
			res = cmp > 0
		case ">=":
			res = cmp >= 0
		}
		return knownVal(res, lv.deps, rv.deps), nil
	case "in":
		items, ok := rv.val.([]any)
		if !ok {
			return k3Val{}, fmt.Errorf("right side of 'in' must be a list")
		}
		for _, it := range items {
			if cmp, ok := compareValues(lv.val, it); ok && cmp == 0 {
				return knownVal(true, lv.deps, rv.deps), nil
			}
		}
		return knownVal(false, lv.deps, rv.deps), nil
	}
	return k3Val{}, fmt.Errorf("unsupported operator %s", n.op)
}

func (c *evalCtx) evalCall(n *exprNode) (k3Val, error) {
	if n.op == "is_set" {
		if len(n.args) != 1 || n.args[0].kind != nodeIdent {
			return k3Val{}, fmt.Errorf("is_set expects 1 identifier")
		}
		name := n.args[0].val.(string)
		val, ok := c.env[name]
		if !ok || val == nil {
			return knownVal(false, map[string]struct{}{name: {}}), nil
		}
		return knownVal(true, map[string]struct{}{name: {}}), nil
	}

	vals := make([]k3Val, 0, len(n.args))
	missing := make(map[string]struct{})
	used := make(map[string]struct{})
	for _, a := range n.args {
		v, err := c.eval(a)
		if err != nil {
			return k3Val{}, err
		}
		if !v.known {
			for k := range v.deps {
				missing[k] = struct{}{}
			}
		} else {
			for k := range v.deps {
				used[k] = struct{}{}
			}
		}
		vals = append(vals, v)
	}
	if len(missing) > 0 {
		return unknownVal(missing), nil
	}

	switch n.op {
	case "years_between", "months_between":
		if len(vals) != 2 {
			return k3Val{}, fmt.Errorf("%s expects 2 dates", n.op)
		}
		d1, ok1 := vals[0].val.(string)
		d2, ok2 := vals[1].val.(string)
		if !ok1 || !ok2 {
			return k3Val{}, fmt.Errorf("%s expects YYYY-MM-DD strings", n.op)
		}
		y1, m1, day1, err := parseISODate(d1)
		if err != nil {
			return k3Val{}, err
		}
		y2, m2, day2, err := parseISODate(d2)
		if err != nil {
			return k3Val{}, err
		}
		if n.op == "years_between" {
			years := y2 - y1
			if m2 < m1 || (m2 == m1 && day2 < day1) {
				years--
			}
			return knownVal(int64(years), used), nil
		}
		months := (y2-y1)*12 + (m2 - m1)
		if day2 < day1 {
			months--
		}
		return knownVal(int64(months), used), nil
	case "between":
		if len(vals) != 3 {
			return k3Val{}, fmt.Errorf("between expects 3 arguments")
		}
		c1, ok1 := compareValues(vals[0].val, vals[1].val)
		c2, ok2 := compareValues(vals[0].val, vals[2].val)
		if !ok1 || !ok2 {
			return k3Val{}, fmt.Errorf("between arguments not comparable")
		}
		return knownVal(c1 >= 0 && c2 <= 0, used), nil
	case "min", "max":
		if len(vals) == 0 {
			return k3Val{}, fmt.Errorf("%s expects at least 1 argument", n.op)
		}
		best, ok := toInt64(vals[0].val)
		if !ok {
			return k3Val{}, fmt.Errorf("%s expects numbers", n.op)
		}
		for _, v := range vals[1:] {
			cur, ok := toInt64(v.val)
			if !ok {
				return k3Val{}, fmt.Errorf("%s expects numbers", n.op)
			}
			if (n.op == "min" && cur < best) || (n.op == "max" && cur > best) {
				best = cur
			}
		}
		return knownVal(best, used), nil
	case "count":
		if len(vals) != 1 {
			return k3Val{}, fmt.Errorf("count expects 1 list argument")
		}
		switch v := vals[0].val.(type) {
		case []any:
			return knownVal(int64(len(v)), used), nil
		case []string:
			return knownVal(int64(len(v)), used), nil
		case []int:
			return knownVal(int64(len(v)), used), nil
		case []int64:
			return knownVal(int64(len(v)), used), nil
		default:
			items, ok := toMemberSlice(vals[0].val)
			if !ok {
				return k3Val{}, fmt.Errorf("count expects a list")
			}
			return knownVal(int64(len(items)), used), nil
		}
	case "sum":
		if len(vals) != 2 {
			return k3Val{}, fmt.Errorf("sum expects (list, field)")
		}
		items, ok := toMemberSlice(vals[0].val)
		field, fok := vals[1].val.(string)
		if !ok || !fok {
			return k3Val{}, fmt.Errorf("sum expects (list, string)")
		}
		var total int64
		missingFields := map[string]struct{}{}
		for _, m := range items {
			raw, exists := m[field]
			if !exists {
				missingFields[field] = struct{}{}
				continue
			}
			v, ok := toInt64(raw) // (or the bool check for any/all)
			if !ok {
				return k3Val{}, fmt.Errorf("sum field %q must be numeric", field)
			}
			total += v
		}
		if len(missingFields) > 0 {
			return unknownVal(missingFields), nil
		}
		return knownVal(total, used), nil
		
	case "any", "all":
		if len(vals) != 2 {
			return k3Val{}, fmt.Errorf("%s expects (list, field)", n.op)
		}
		items, ok := toMemberSlice(vals[0].val)
		field, fok := vals[1].val.(string)
		if !ok || !fok {
			return k3Val{}, fmt.Errorf("%s expects (list, string)", n.op)
		}
		hasUnknown := false
		for _, m := range items {
			raw, exists := m[field]
			if !exists {
				hasUnknown = true
				continue
			}
			b, ok := raw.(bool)
			if !ok {
				return k3Val{}, fmt.Errorf("%s field %q must be bool", n.op, field)
			}
			if n.op == "any" && b {
				return knownVal(true, used), nil
			}
			if n.op == "all" && !b {
				return knownVal(false, used), nil
			}
		}
		if hasUnknown {
			return unknownVal(used), nil
		}
		return knownVal(n.op == "all", used), nil
	default:
		return k3Val{}, fmt.Errorf("unknown function %q", n.op)
	}
}

func toMemberSlice(v any) ([]map[string]any, bool) {
	switch s := v.(type) {
	case []map[string]any:
		return s, true
	case []any:
		out := make([]map[string]any, 0, len(s))
		for _, item := range s {
			m, ok := item.(map[string]any)
			if !ok {
				return nil, false
			}
			out = append(out, m)
		}
		return out, true
	default:
		return nil, false
	}
}

func parseISODate(s string) (int, int, int, error) {
	parts := strings.Split(s, "-")
	if len(parts) != 3 {
		return 0, 0, 0, fmt.Errorf("invalid ISO date %q", s)
	}
	y, err1 := strconv.Atoi(parts[0])
	m, err2 := strconv.Atoi(parts[1])
	d, err3 := strconv.Atoi(parts[2])
	if err1 != nil || err2 != nil || err3 != nil || m < 1 || m > 12 || d < 1 || d > daysInMonth(y, m) {
		return 0, 0, 0, fmt.Errorf("invalid ISO date %q", s)
	}
	return y, m, d, nil
}

// daysInMonth returns the number of days in month m of year y using the
// Gregorian leap-year rules. The caller passes a month in the range 1-12.
func daysInMonth(y, m int) int {
	switch m {
	case 4, 6, 9, 11:
		return 30
	case 2:
		if y%400 == 0 || (y%4 == 0 && y%100 != 0) {
			return 29
		}
		return 28
	default:
		return 31
	}
}

func compareValues(a, b any) (int, bool) {
	if ai, aok := toInt64(a); aok {
		if bi, bok := toInt64(b); bok {
			switch {
			case ai < bi:
				return -1, true
			case ai > bi:
				return 1, true
			default:
				return 0, true
			}
		}
	}
	if as, aok := a.(string); aok {
		if bs, bok := b.(string); bok {
			return strings.Compare(as, bs), true
		}
	}
	if ab, aok := a.(bool); aok {
		if bb, bok := b.(bool); bok {
			if ab == bb {
				return 0, true
			}
			if !ab && bb {
				return -1, true
			}
			return 1, true
		}
	}
	return 0, false
}

func resolveParameterValue(p ParameterSpec, asOf string) (any, bool) {
	var chosen any
	var bestFrom string
	found := false
	for _, pv := range p.Values {
		if pv.From <= asOf && (!found || pv.From > bestFrom) {
			chosen = pv.Value
			bestFrom = pv.From
			found = true
		}
	}
	return chosen, found
}

func sortedKeys(m map[string]struct{}) []string {
	out := make([]string, 0, len(m))
	for k := range m {
		out = append(out, k)
	}
	sort.Strings(out)
	return out
}
