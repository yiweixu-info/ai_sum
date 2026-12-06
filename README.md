# The Effects of One-Sided AI-Generated Summaries on Online Health Information Seeking and Processing

Data and analysis code for:

> Xu Y, Dash S, Kang S, Liao W, Spiro ES. The Effects of One-Sided AI-Generated Summaries on Online Health Information Seeking and Processing: Randomized Controlled Survey Experiment. *JMIR AI*. http://doi.org/10.2196/91521

Preregistration: Open Science Framework, https://doi.org/10.17605/OSF.IO/N9E7X

## Contents

| File | Description |
| --- | --- |
| `data/df_anonymized.csv` | Survey responses exported from Qualtrics (2,025 responses), anonymized |
| `data/prolific_demo_anonymized.csv` | Prolific submission status and demographics (2,076 submissions), anonymized |
| `data_processing.R` | Keeps the 2,004 approved participants and builds the analysis variables |
| `my_functions.R` | Helper functions for the analyses |
| `data_analysis.Rmd` | Reproduces every result reported in the manuscript |
| `data_analysis.html` | The knitted analysis, with all code and output |
| `output/` | Tables, figures and the processed dataset, written when the Rmd is knitted |

## How to reproduce

1. Install R (4.3 or later) and the required packages:

   ```r
   install.packages(c("dplyr", "tidyr", "ggplot2", "emmeans", "car", "sandwich",
                      "lmtest", "broom", "interactions", "patchwork", "knitr", "rmarkdown"))
   ```

2. Open `data_analysis.Rmd` (in RStudio, open the folder as a project or set the working directory to this folder) and click **Knit**, or run:

   ```r
   rmarkdown::render("data_analysis.Rmd")
   ```

The analysis was last run with R 4.3.3, dplyr 1.1.4, emmeans 1.10.0, car 3.1.2, sandwich 3.1.0, lmtest 0.9.40, interactions 1.3.0, jtools 2.3.2, ggplot2 3.4.4 and patchwork 1.2.0. The full session information is printed at the end of `data_analysis.html`.

## Where each result is in the analysis

| Manuscript | Section of `data_analysis.Rmd` | Output file |
| --- | --- | --- |
| Methods: sample size, pilot, completion time, condition and topic sizes, Cronbach's alpha | Participants and measures | |
| Figure 2 | Figure 2 | `output/Figure2_main_outcomes.png` |
| Table 1 and Results for H1, H2 and RQ1 | H1 and RQ1; H2 and RQ1; Table 1 | `output/Table1.csv` |
| Results for RQ2A, Figure 3 | RQ2A | `output/RQ2A_familiarity_moderation.csv`, `output/Figure3_JN_familiarity.png` |
| Results for RQ2B, Figure 4 | RQ2B | `output/RQ2B_trust_moderation.csv`, `output/Figure4_JN_trust.png` |
| Results for RQ3 | RQ3 | `output/RQ3_logistic_regression.csv` |

## About the data

Participants were recruited on Prolific and completed the survey on Qualtrics in April 2025. To protect participants' privacy, the files were anonymized before sharing:

- Prolific IDs were replaced with random participant codes (`participant_id`, P0001 to P2077). The same participant has the same code in both files, so they can be joined on `participant_id`.
- Removed from the survey file: Qualtrics response IDs, IP addresses, geolocation, recipient fields, end and recorded timestamps, browser version and screen resolution. The start date is kept without the time of day.
- Removed from the Prolific file: Prolific participant and submission IDs, completion codes, completed/reviewed/archived timestamps, number of prior approvals and fluent languages. The start date is kept without the time of day; country of birth is grouped as United States vs outside the US; first language is grouped as English, Spanish or Other.
- `CONSENT_REVOKED` and `DATA_EXPIRED` in the Prolific file are Prolific's own codes for demographics a participant withdrew or that had expired.

`df_anonymized.csv` keeps the Qualtrics layout: row 1 holds variable names, row 2 the question wording and row 3 Qualtrics import IDs. `data_processing.R` drops rows 2 and 3. Variable construction is documented in comments in `data_processing.R`; full question wording is in row 2 of the survey file and in Multimedia Appendix 2 of the paper.

Of the 2,025 survey responses, 2,004 belong to participants whose Prolific submission was approved (`Status == "APPROVED"` in the Prolific file); only these are analyzed.
