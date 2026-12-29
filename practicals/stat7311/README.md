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

Sessions 07 and 08-11 completed successfully in fresh R 4.5.3 sessions before
this reorganisation. The repository copies change their data URL to `data/`;
the underlying dataset blobs are unchanged. Sessions 01 and 13 were parsed
for syntax; full execution is not claimed for those sessions.

Packages depend on the script: tidyverse, gtsummary, labelled, flextable, psych,
car, writexl and REdaS. Install the packages used by the selected practical.
Use three decimal places for reported p-values, or `<0.001`.

Keep private participant data and completed student submissions outside this
public repository. For AI-assisted work, follow the course condition to keep
data and numerical results out of the AI conversation and verify code locally.
