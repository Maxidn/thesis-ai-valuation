# Human and AI valuation and willingness to pay for AI assistance

This public repository contains working analysis code for a thesis on human valuation, AI valuation and willingness to pay across 12 scenarios, four expected-value gap groups and two presentation formats. The original code is being collected and checked; full reproduction of the submitted thesis has not been verified.

## Layout

- `expected-value/`: original expected-value notebook and verification notes.
- `analysis/`: R scripts for grouped analyses, sensitivity, mixed models, attitudes and response times.
- `figures/`: plotting code.
- `data/`: limited de-identified scenario response values without participant linkage.
- `docs/`: documentation and variable definitions.
- `checks/`: comparisons against the submitted thesis.

## Reproducibility and privacy

Verify scenario calculations against Table 4.1 and compare analysis outputs against Chapter 5 before treating results as reproduced. Scripts require authorized local inputs and may contain exploratory or superseded models. Personal paths have been replaced where identified. The data folder contains only the three response values per scenario in shuffled order. Participant identifiers, other individual-level fields, fitted objects and notebook outputs are not included. Removing identifiers does not guarantee anonymity.
