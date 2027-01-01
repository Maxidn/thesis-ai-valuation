# Expected-Value Calculations

This folder contains `Expected value calculations.ipynb`, a working notebook used to explore expected values in binary classification scenarios for the thesis. It combines outcome payoffs, a fixed base rate and a signal detection model of human performance.

## What the notebook does

- Calculates an optimal decision criterion and conditional classification probabilities.
- Computes expected values for ideal, non-ideal, guessing and modeled human performance, together with predictive values.
- Varies selected payoff parameters and human sensitivity, then exports the results to `expected_value_results.xlsx` in the current working directory.

## Requirements and use

Run the cells in order in Jupyter Notebook or JupyterLab. The notebook imports NumPy, SciPy, pandas, Matplotlib and seaborn. An Excel-writing engine such as `openpyxl` is also needed for the export. The saved notebook outputs were removed from the repository.

## Verification status

This is a working notebook, not a verified reproduction of the final thesis scenarios. Before interpreting or modifying results:

1. Check the decision criterion calculation. The function returns beta, but a later function appears to use that value as ln(beta), as defined in the thesis.
2. Check the payoff and sensitivity ranges. The notebook varies one payoff at a time and `numpy.arange` excludes its stop value.
3. Identify the exact code and inputs used for the submitted thesis, then compare the 12 selected scenarios with Table 4.1.

The output filename was made generic for this repository. No thesis results should be inferred from the notebook until these checks have been completed.

## Original calculation workbook

`expected_value_calculation_results.xlsx` contains 480 model-generated parameter combinations and expected-value calculations, including a fixed base rate of 0.3. It does not contain participant response columns. The workbook is preserved as an original output; its relationship to the final selected thesis scenarios and the criterion issue above still requires verification.
