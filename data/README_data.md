# Data preparation

Use an authorised UK Biobank workspace. Set the input and output paths in script 00. The [file list](input_files.csv) gives each input path relative to `data/raw/`. Intermediate files are written to `data/derived/`. Repeated runs replace outputs.

- The baseline exports already account for withdrawals. The longitudinal incidence and control extracts are separate inputs.
- The two lists in `24hr/` contain Participant.ID after energy screening. The over1 list requires at least one valid WebQ and over2 requires at least two. Both are study inputs. Their original creation was separate from the notebooks.
- Script 02 assembles the split WebQ files. If combined files are already available, put 24hrnutrient.csv, 24hrfoodgroup.csv and 24hrfood.csv in `data/derived/24hr/` and start at the Nutrients section.
- The code uses the original field names and column positions. Confirm the order of exported variables and participant rows before scoring. See [key variables](data_dictionary.csv).
- For sensitivity analyses, supply the L40 source file with Participant.ID and Source.of.report.of.L40..psoriasis. Keep the original source labels.

Run scripts 05 and 07 in the session used for preparation. For script 09, inspect the biomarker names in columns 139–147 before running the bootstrap. The original forest plot and heatmap in script 11 use separate plotting inputs.

## Packages

Install missing packages once in your R environment. Plotting packages are only needed for script 11.

```r
install.packages(c("psych", "reshape2", "tableone", "lubridate", "stringr",
                   "tidyr", "purrr", "tibble", "survival", "dplyr"))
install.packages(c("ggplot2", "survminer", "cowplot", "knitr", "forestploter"))
```
