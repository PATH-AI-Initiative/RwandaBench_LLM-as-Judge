# LLM-as-a-Judge: Evaluation of LLM Judges in Global Health

Analysis code for **"Human Evaluators vs. LLM-as-a-Judge: Toward Scalable, Real-Time Evaluation of GenAI in Global Health"** (Williams, Rutunda, Nzabakira & Mateen, 2025).

This repository contains scripts to reproduce all analyses, figures, and tables from the paper. The pipeline compares five LLM-judges and six expert human clinicians evaluating AI-generated and human-generated responses to clinical decision support queries from Rwandan community health workers, across 11 evaluation criteria.

## Repository Structure

```
R/
  00_utils.R                Shared config, data loading, helpers, plotting theme
  01_agreement.R            Agreement & reliability analysis (Figure 1, sTables 1-2)
  02_fit_model.R            Bayesian cumulative ordinal model fitting
  03_judge_analysis.R       Individual judge contrasts + ROPE (Figures 3A-B, 4, sFigs 1-2)
  04_jury_analysis.R        Jury weight optimisation + contrasts (Figure 3C)
  05_bias_analysis.R        Length bias + within-family bias (Figure 2)
  06_language_comparison.R  Cross-language analysis + cost (Figure 5)
  run_all.R                 Master pipeline script
python/
  validate_data.py          Validate raw model evaluation JSON outputs
  reshape_to_long.py        Convert validated wide-format data to long format
data/                       Input data (see data/README.md)
  runs/                     Raw evaluation CSVs (one per run, with language column)
  evaluator_id.csv          Human evaluator ID mapping
  labelMap.json             Criterion name mapping for human evaluations
fits/                       Saved brms model objects (.rds)
outputs/                    Analysis output tables (CSV)
plots/                      Generated figures (PNG)
```

## Requirements

### R (>= 4.3)

Install all R dependencies:

```r
install.packages(c(
  "tidyverse", "janitor", "brms", "cmdstanr", "emmeans",
  "irr", "DescTools", "quadprog", "lpSolve",
  "cowplot", "tidytext", "stringi", "purrr", "coda"
))

# cmdstanr requires CmdStan:
cmdstanr::install_cmdstan()
```

### Python (>= 3.9)

Only the standard library is required for the Python preprocessing scripts.

## Quick Start

### Data preprocessing (if starting from raw evaluation outputs)

Place raw CSV files in `data/runs/`. Each file must include a `language` column (`EN` or `RW`). Files are processed alphabetically and assigned sequential run numbers.

```bash
python python/validate_data.py        # data/runs/*.csv -> data/01_validated.csv
python python/reshape_to_long.py      # data/01_validated.csv -> data/02_long.csv
```

### Full pipeline (from long-format data)

Set your working directory to the repository root, then:

```r
source("R/run_all.R")
```

This runs all analysis scripts in order, saving model fits to `fits/`, tables to `outputs/`, and figures to `plots/`.

### Individual scripts

Each numbered R script can be run independently, provided its inputs exist. All scripts assume the working directory is the repository root.

```r
source("R/00_utils.R")          # Always source this first
source("R/01_agreement.R")      # Requires: data/02_long.csv
source("R/02_fit_model.R")      # Requires: data/02_long.csv
source("R/03_judge_analysis.R") # Requires: fitted model from 02 or fits/fit_en.rds
# ... etc.
```

## Extending to New Models

To add a new LLM-judge to the analysis:

1. **Run the new judge** on the same set of query-response pairs, producing a CSV with columns matching the expected format (see `data/README.md`). Include a `language` column.

2. **Place the CSV** in `data/runs/` and re-run the preprocessing pipeline.

3. **Update the model-family table** in `R/00_utils.R` to include the new model name and its family (used for within-family bias analysis):
   ```r
   MODEL_FAMILIES <- tribble(
     ~model,             ~family,
     # ... existing models ...
     "new-model-name",   "NewProvider",
   )
   ```

4. **Delete cached fits** in `fits/` and **re-run the pipeline** with `source("R/run_all.R")`.

## Figures Produced

| Script | Figure | Description |
|--------|--------|-------------|
| `01_agreement.R` | Figure 1 | Pairwise agreement scatter (kappa vs tau-b) |
| `05_bias_analysis.R` | Figure 2 | Length bias (A) and within-family bias (B) forest plots |
| `03_judge_analysis.R` | Figure 3A-B | Global OR forest plot; by-criterion ROPE heatmap |
| `04_jury_analysis.R` | Figure 3C | Jury by-criterion ROPE heatmap |
| `03_judge_analysis.R` | Figure 4 | Stacked predicted probabilities (selected criteria) |
| `06_language_comparison.R` | Figure 5 | Cost vs. severity by language |
| `03_judge_analysis.R` | sFigure 1 | Full expected score heatmap |
| `03_judge_analysis.R` | sFigure 2 | Full stacked predicted probabilities |

## Citation

```bibtex
@article{williams2025llmasjudge,
  title={Human Evaluators vs. LLM-as-a-Judge: Toward Scalable, Real-Time Evaluation of GenAI in Global Health},
  author={Williams, Gwydion and Rutunda, Samuel and Nzabakira, Floris and Mateen, Bilal A},
  journal={medRxiv},
  year={2025},
  doi={10.1101/2025.10.27.25338910}
}
```

## License

CC-BY 4.0 International
