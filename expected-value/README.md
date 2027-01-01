# Expected value

`Simulation_code.ipynb` is the original local notebook for calculating scenario expected values. Saved notebook outputs and execution counts have been removed; the code has not been changed or validated.

## Verification required

- Compare the notebook's criterion calculation with the thesis: the function returns beta, but the later calculation appears to use that value as ln(beta). Check which original code produced the thesis results before changing or interpreting it.
- The notebook varies one payoff at a time and uses Python `arange`, which excludes its stop value. Check the parameter grid and selected scenarios against the submitted thesis.
- Reproduce the 12 scenarios in Table 4.1 before treating this notebook as a verified replication. Confirm the input values, output labels and software versions.

Keep participant responses, identifiers, notebook outputs and local paths outside the public repository.
