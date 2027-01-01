# Subjective Utility and Willingness to Pay for AI Assistance

This repository contains materials from a master's thesis on how people value human judgment and AI assistance in binary classification decisions. The study compares participants' assessments with an expected-value benchmark and examines whether presentation format and participant characteristics are associated with their responses.

## Study overview

- **Design:** 90 participants evaluated 12 scenarios each, producing 1,080 scenario responses.
- **Decision environment:** Scenarios were selected across four expected-value gap groups. Participants saw performance information in either a diagnostic or a predictive-value format.
- **Responses:** Participants rated the human editor and AI detector and reported their willingness to pay for an idealized AI detector.
- **Analysis:** The thesis uses grouped analyses, mixed-effects models, and exploratory analyses of participant characteristics, attitudes and response times.

## Repository contents

| Folder | Contents |
| --- | --- |
| [expected-value/](expected-value/) | Python notebook and original workbook for expected-value calculations, with verification notes. |
| [analysis/](analysis/) | R scripts for grouped analyses, sensitivity, mixed models, pre-task attitudes and response times. |
| [figures/](figures/) | Selected numbered thesis figures and an R plotting script. |
| [data/](data/) | A limited, de-identified file containing the three response values per scenario. |
| [docs/](docs/) | Placeholder for documentation needed for reproduction. |
| [checks/](checks/) | Placeholder for comparisons between the code and the submitted thesis. |

The folder README files describe the available materials and their requirements in more detail.

## Working with the materials

The Python notebook requires Jupyter and the packages listed in the [expected-value README](expected-value/README.md). The R scripts require the packages listed in the [analysis README](analysis/README.md) and locally supplied input data. Paths were changed to relative filenames where personal paths were identified.

The public response file is limited to three response columns, with rows shuffled and no participant linkage, scenario identifiers or presentation-format information. It cannot reproduce the repeated-measures or condition-specific analyses. Removing identifiers does not guarantee anonymity.

## Verification status

This repository is a collection of working research materials, not a verified reproduction of all final thesis results. Some R scripts contain exploratory or earlier model specifications. The expected-value notebook and workbook require verification against the thesis, including a possible discrepancy in the use of beta and its natural logarithm. See the [expected-value README](expected-value/README.md) before interpreting those outputs.

Before reproducing a result, verify the input dataset, filters, model specification, software versions and relevant thesis table or figure. Participant-level identifiers and the full analysis datasets are not included.
