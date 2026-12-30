# Diet quality, genetic risk and incident psoriasis: analysis code

This repository contains R scripts for the UK Biobank study *Associations between diet quality, genetic risk of psoriasis, and psoriasis incidence: a prospective cohort study*.

## How to run

1. Open `diet-quality-psoriasis.Rproj` in RStudio.
2. Prepare the [private input files](data/README_data.md) and check the paths in `R/00_setup.R`.
3. Run the setup script, then work through the numbered scripts in the same session. Use **Ctrl + Enter** to run the current expression or a selected block.

The objects appear in the RStudio Environment as each section runs. For the main preparation and Cox models, the following command runs scripts 00–04 and 06 in order.

```r
source("run_pipeline.R")
```

## Repository structure

| Script | Analysis |
| --- | --- |
| [00](R/00_setup.R) | Packages and paths |
| [01](R/01_data_preparation.R) | Study population and baseline characteristics |
| [02](R/02_dietary_intake_preparation.R) | WebQ energy screening and average dietary intake |
| [03](R/03_diet_quality_indices.R) | Ten diet quality indices and their variants |
| [04](R/04_survival_and_covariates.R) | Follow-up, incident psoriasis and covariates |
| [05](R/05_descriptive_statistics.R) | Descriptive tables and baseline food frequency questionnaire |
| [06](R/06_cox_models.R) | Three Cox models for continuous scores and quartiles |
| [07](R/07_food_component_analysis.R) | Food group means and zero intakes |
| [08](R/08_genetic_interaction.R) | Subgroup models and the PDI × PRS interaction |
| [09](R/09_mediation_analysis.R) | Bootstrap mediation analysis |
| [10](R/10_sensitivity_analysis.R) | Alternative definitions of incident psoriasis |
| [11](R/11_visualisation.R) | Survival curves and summary plots |

## Results

Model tables are written to `results/tables/`. Script 10 runs each alternative case definition from the original scoring population and writes separate tables for each definition. Run individual figure sections in script 11 as needed.

## Data availability

Individual-level data are available to approved researchers through [UK Biobank](https://www.ukbiobank.ac.uk/). No participant data are included here.

## Code availability

See the [analysis notes](manuscript/Supplementary_Methods_Code_Reproducibility.md) and [code availability statement](manuscript/Code_Availability_Statement.md). Please cite the associated paper when using the code.
