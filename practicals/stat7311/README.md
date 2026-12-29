# STAT7311 practical resources

| Session | Practical | Files |
|---|---|---|
| 01 | [Introduction to R](s01_introduction/) | R, TXT and RStudio project |
| 07 | [Descriptive analysis](s07_descriptive/) | R, TXT and RStudio project |
| 08-11 | [Bivariable analysis](s08_11_bivariable/) | R, TXT and RStudio project |
| 13 | [AI-assisted analysis](s13_ai_analysis/) | R, TXT and RStudio project |

Download the repository ZIP or clone it, then open the project inside the chosen
session folder. Each R/TXT pair is identical. Data preparation uses native `|>`
pipes; ggplot layers use `+`.

Session 14 is a reporting practical using outputs from Session 13. Its Word
handout and slide deck are supplied through the course materials, rather than
publishing book or course-document sources here.

All four scripts (S01, S07, S08-11 and S13) completed end-to-end in fresh R
4.6.2 sessions on 29 December 2026, using the repository's exact teaching
datasets. Tables and figures were generated successfully. CSVs are read from
the session's data folder, the repository's shared data folder, or the GitHub
URL, in that order. The S13 prevalence plot and verification table both use
approximate Wald 95% confidence intervals.

Packages depend on the script: tidyverse, gtsummary, labelled, flextable, psych,
car, writexl and REdaS. Install the packages used by the selected practical.
Use three decimal places for reported p-values, or `<0.001`.

Keep private participant data and completed student submissions outside this
public repository. For AI-assisted work, follow the course condition to keep
data and numerical results out of the AI conversation and verify code locally.
