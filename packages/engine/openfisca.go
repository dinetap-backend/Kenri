package engine

import "errors"

// OpenFiscaRequest mirrors a minimal OpenFisca entity/period payload.
type OpenFiscaRequest struct {
	Persons    map[string]map[string]map[string]any `json:"persons"`
	Households map[string]map[string]map[string]any `json:"households,omitempty"`
	Period     string                               `json:"period"`
	Person     string                               `json:"person,omitempty"`
	Household  string                               `json:"household,omitempty"`
}



// EvaluateOpenFisca adapts an OpenFisca-style entity/period payload into Kenri Inputs.
func EvaluateOpenFisca(rp *Rulepack, req OpenFiscaRequest, asOf string) (Decision, error) {
	if len(req.Persons) == 0 {
		return Decision{}, errors.New("openfisca payload has no persons")
	}
	personID := req.Person
	if personID == "" {
		for k := range req.Persons {
			if personID == "" || k < personID {
				personID = k
			}
		}
	}
	vars, ok := req.Persons[personID]
	if !ok {
		return Decision{}, errors.New("requested person not found in openfisca payload")
	}
	in := make(Inputs, len(vars))
	for varName, periods := range vars {
		if v, ok := periods[req.Period]; ok {
			in[varName] = v
		} else if v, ok := periods[asOf]; ok {
			in[varName] = v
		}
	}
	return Evaluate(rp, in, asOf, Options{IncludeHints: true})
}
