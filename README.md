# Code and results for Relative Measurement Uncertainty Paper

[![Preprint](https://img.shields.io/badge/preprint-PsyArXiv-1E90FF)](https://osf.io/preprints/psyarxiv/h54k8)
![License](https://img.shields.io/github/license/giac01/8_bayes_reliability)
![Docker](https://img.shields.io/badge/docker-bignardig%2Ftidyverse461-2496ED?logo=docker&logoColor=white)
![R](https://img.shields.io/badge/R-4.6.1-276DC3?logo=r&logoColor=white)
![Stan](https://img.shields.io/badge/Stan-brms%20%2F%20cmdstanr-B2001D?logo=stan&logoColor=white)
![Last Commit](https://img.shields.io/github/last-commit/giac01/8_bayes_reliability)
![Repo Size](https://img.shields.io/github/repo-size/giac01/8_bayes_reliability)

Code for simulation studies and analyses accompanying the preprint:

> **A general method for estimating reliability using Bayesian Measurement Uncertainty**
> Giacomo Bignardi, Rogier Kievit, Paul-Christian Bürkner
> PsyArXiv, November, 2026. [osf.io/preprints/psyarxiv/h54k8](https://osf.io/preprints/psyarxiv/h54k8)

<details>
<summary>Abstract</summary>

Unreliable measurement can lead to lower statistical power, attenuated effect sizes and residual confounding. However, estimating reliability can be challenging for complex cognitive and behavioural assessments without test-retest data. Most statistical methods for assessing reliability with a single test administration are designed for fixed-item questionnaires. We introduce a novel Bayesian procedure called relative measurement uncertainty (RMU) for estimating reliability that can be broadly applied, including to many widely used computational models. Our approach draws pairs of samples from each subject's posterior and calculates the correlation between draws. We demonstrate analytically and via simulation that this method provides accurate reliability estimates and well-calibrated credible intervals across linear factor, signal detection and reinforcement learning models. Simulations found that RMU was more accurate (lower root mean square error) than existing measures (coefficient alpha, coefficient H, split-half), but more importantly, it can be applied across a wide range of computational models. RMU offers a general method for estimating reliability, leveraging the modelling flexibility of Bayesian statistical methods.

</details>

## Where to start

Open `8_bayes_reliability.Rproj` in RStudio (or set the working directory to the repository root), then:

| I want to… | Open / run | Notes |
|---|---|---|
| Learn how to use RMU on my own data | [`tutorial_rmu_sum_score_reliability.html`](tutorial_rmu_sum_score_reliability.html), [`tutorial_calculating_rmu_bandit.html`](tutorial_calculating_rmu_bandit.html), [`tutorial_calculating_rmu_gonogo.html`](tutorial_calculating_rmu_gonogo.html) | Rendered tutorials; the `.qmd` sources can be run as-is (see [Tutorials](#tutorials)) |
| See the applied example | [`applied_example_pike/02_02_pike_2026_bandit.html`](applied_example_pike/02_02_pike_2026_bandit.html) | Rendered output, nothing to run |
| Reproduce the applied example | `applied_example_pike/02_02_pike_2026_bandit.qmd` | Downloads the fitted models from Zenodo if missing (~4 GB); no edits needed (see [Applied example](#applied-example)) |
| Reproduce the simulation tables and figures | `2_study1_2_analysis.R`, `3_study2_2_analysis.R`, `4_study3_2_analysis.R` | Each downloads the simulation results from Zenodo if missing (see [Simulation results](#simulation-results)) |
| Rerun the simulations from scratch | `*_0_slurm` (HPC) or `*_0_run_in_command_line` (Docker) | Takes days on an HPC cluster (see [Structure](#structure)) |

## Environment

All code runs in the **`bignardig/tidyverse461`** Docker container (**R 4.6.1**; on the HPC the same container is used as a Singularity image, `tidyverse461.sif`). Different tags were used at different stages of the project:

| Stage | Scripts | Container |
|---|---|---|
| Study 1 and Study 2 simulations | `2_study1_1_simulate.R`, `3_study2_1_simulate.R` | `bignardig/tidyverse461:v2` |
| Study 3 simulations | `4_study3_1_simulate.R`, `5_study3_1_simulate_320trials.R`, `6_study3_1_simulate_240pps.R` | `bignardig/tidyverse461:v3` (adds the `libtbb-dev` system library needed by the Stan model) |
| Analysis scripts and applied-example model fitting | `*_2_analysis.R`, `applied_example_pike/02_01_*.R` | `bignardig/tidyverse461:v5` |
| Tutorials and applied-example notebook | `tutorial_*.qmd`, `applied_example_pike/02_02_pike_2026_bandit.qmd` | `bignardig/tidyverse461:v6` (updates `gbtoolbox`, in which `reliability()` was renamed `rmu()`) |

The simulation results in `results/` were produced with the v2/v3 containers; the summary tables and figures (`results_tables/`, `plots/`) are produced from them with v5. Each `_2_analysis.R` script states this in its header. The container does not include cmdstan (v2.39.0), which is installed separately and pointed to with `cmdstanr::set_cmdstan_path()` in the simulation scripts.

The only difference between v5 and v6 is the version of [`gbtoolbox`](https://github.com/giac01/gbtoolbox): in v6 the RMU function is called `rmu()` and gains methods for fitted `brms` and `hBayesDM` model objects. The simulation and analysis scripts call it by its old name, `reliability()`, which still works in v6 (it is a deprecated alias for `rmu()` that gives identical results), so in practice either container can be used for the analysis scripts. The tutorials and the applied-example notebook use `rmu()` and therefore need v6.

## Structure

- `install_packages.R` — checks a list of required R packages and installs any that are missing
- `1_setup.R` — loads packages and sources all helper functions in `helper_functions/`
- `2_*`, `3_*`, `4_*`, `5_*`, `6_*` — simulation and analysis scripts for each study (see below)
- `9_manuscript_normal_posterior_plot_withpoints.R` — generates the normal-posterior illustrative figure used in the manuscript
- `helper_functions/` — shared R functions (simulation, model-fitting, and reliability-estimation helpers); `helper_functions/deprecated/` holds superseded or unused functions kept for reference (not loaded by `1_setup.R`)
- `stan_models/` — Stan models used in the paper (`stan_inequiv_factor_model_v16.stan` for Study 1; `stan_two_arm_bandit_v6.stan` for Study 3 and the applied example); `stan_models/old/` holds earlier development versions kept for reference
- `data/` — the openly available datasets used by the tutorials and applied example (see [Data sources and licences](#data-sources-and-licences) below)
- `download_simulation_results_from_zenodo.R` — downloads the raw simulation results from Zenodo into `results/` (see [Simulation results](#simulation-results) below)
- `results/` — raw simulation output (empty on GitHub; download it from [Zenodo](https://doi.org/10.5281/zenodo.23340581))
- `results_tables/` — summary tables produced by the `_2_analysis.R` scripts
- `applied_example_pike/` — worked applied example fitting the RMU method to real reinforcement-learning data (see [Applied example](#applied-example) below)
- `tutorial_calculating_rmu_gonogo.qmd`, `tutorial_rmu_sum_score_reliability.qmd`, `tutorial_calculating_rmu_bandit.qmd` — worked tutorials (see [Tutorials](#tutorials) below)

There are three studies, each simulating data from a different measurement model, fitting it with Stan/brms, and computing RMU reliability alongside classical benchmarks (coefficient alpha, coefficient H, split-half). Each study has a `_0_slurm` job script (submits the simulation to an HPC cluster), a `_1_simulate.R` script (runs the simulation for one seed/job), and a `_2_analysis.R` script (collates and summarises results across jobs).

### Study 1 — Linear factor model (`2_study1_*`)

Simulates single-factor data across a range of sample sizes and loading patterns, fits the Bayesian factor model in Stan, and compares RMU reliability against coefficient alpha, coefficient H, and split-half reliability.

- `2_study1_0_slurm` — HPC job submission script
- `2_study1_0_run_in_command_line` — runs the simulation locally in the project's Docker container
- `2_study1_1_simulate.R` — for each combination of sample size and loading set, simulates data and fits `stan_models/stan_inequiv_factor_model_v16.stan`
- `2_study1_2_analysis.R` — reads in and summarises the simulation output (bias, RMSE, coverage) across conditions

Simulation functions used: **`sim_factor_stnd`** (generates standardised-loading factor data), **`run_study1_simulation`** (orchestrates simulation + Stan fit + reliability estimation for one condition, internally calling `coef_h` for coefficient H and `gbtoolbox::reliability()` for the RMU correlation from posterior draws)

### Study 2 — Signal detection (SDT) model (`3_study2_*`)

Simulates binomial hit/false-alarm data from a signal-detection model across sample sizes, number of items/trials, and between-subject variability in sensitivity, then fits the model with `brms`.

- `3_study2_0_slurm` — HPC job submission script
- `3_study2_0_run_in_command_line` — runs the simulation locally in the project's Docker container
- `3_study2_1_simulate.R` — for each parameter combination, simulates SDT data and fits the binomial probit model via `brms`/`cmdstanr`
- `3_study2_2_analysis.R` — collates results and compares them against population reliability estimates

Simulation functions used: **`sim_sdt_binomial`** (generates per-subject hit/false-alarm counts from sensitivity and criterion parameters), **`run_study2_simulation`** (orchestrates simulation + brms fit + reliability estimation, internally calling `gbtoolbox::reliability()` for the RMU correlation from posterior draws)

### Study 3 — Reinforcement-learning (two-armed bandit) model (`4_study3_*`, `5_study3_*`, `6_study3_*`)

Simulates choice/outcome sequences from a Rescorla-Wagner-style reinforcement-learning model across sample sizes, trial counts, and between-subject variability in learning rate, then fits `stan_models/stan_two_arm_bandit_v6.stan`.

- `4_study3_0_slurm` — main HPC job submission script (array job looping over sample size/trial-count/learning-rate-sd/rep combinations)
- `4_study3_0_run_in_command_line` — runs the simulation locally in the project's Docker container
- `4_study3_1_simulate.R` — main simulation across sample sizes/trial counts/learning-rate variability, using full MCMC
- `5_study3_0_slurm`, `5_study3_1_simulate_320trials.R` — the n_trials = 320 condition split out into its own array job, since a single fit at this size can take >12h (see the header comments in `5_study3_0_slurm` for why)
- `6_study3_0_slurm`, `6_study3_1_simulate_240pps.R` — the n_pps = 240 condition (missing from the original sweep), with one simulation per array task rather than a loop over several rows (see the header comments in `6_study3_0_slurm`)
- `4_study3_2_analysis.R` — collates and summarises results across all three simulation scripts above (`4_`, `5_`, `6_`)

Simulation functions used: **`sim_ri`** (simulates trial-by-trial choices/outcomes from learning rate, decision noise, and reward probabilities, using **`g_normaluniform`** to draw individual differences in learning rate/decision noise and **`g_softmax`** to convert beliefs into choice probabilities), **`run_study3_simulation`** (orchestrates simulation + full-MCMC Stan fit + reliability estimation, called by all three simulation scripts above)

## Simulation results

The raw simulation output is too large for GitHub, so it is archived on Zenodo: **[doi:10.5281/zenodo.23340581](https://doi.org/10.5281/zenodo.23340581)** (`8_bayes_reliability_results.zip`, ~255 MB). It contains one `.rds` file per HPC job: `study1_results/` (1,685 files), `study2_results/` (1,436 files) and `study3_results/` (15,673 files). These are the files that all summary tables and figures in the paper are computed from.

To reproduce the tables and figures without re-running the simulations (which takes days on an HPC cluster), run this from the repository root:

```r
source("download_simulation_results_from_zenodo.R")
```

This downloads the archive, checks it is complete, and unzips it into `results/`. You can then run `2_study1_2_analysis.R`, `3_study2_2_analysis.R` and `4_study3_2_analysis.R`. You can also skip this step: if a study's folder in `results/` is empty, its analysis script runs the download script itself before continuing.

## Applied example

`applied_example_pike/` applies RMU to real data: reinforcement-learning parameters from the Fluctuating Bandit task in [Pike et al. (2026)](https://www.cambridge.org/core/journals/psychological-medicine/article/recoverability-reliability-and-generalizability-of-reward-processing-parameters-and-relation-to-mental-health-symptoms/C909E875D2E161CE597FCDCEBD704562#article) (data in `data/pike_2026/`), fit with `hBayesDM::bandit4arm_4par()`. RMU is compared against test-retest and split-half reliability.

Fitting the models takes many hours, so the fitted models (~4 GB) are archived on Zenodo: **[doi:10.5281/zenodo.24203448](https://doi.org/10.5281/zenodo.24203448)**. To reproduce the applied example without refitting, run `applied_example_pike/02_00_download_model_fits_from_zenodo.R`. It downloads any fits not already in `data/pike_2026/model_fits/`, checks each file's checksum, and can be re-run safely. Then render `02_02_pike_2026_bandit.qmd`. You can also skip this step: if any fits are missing, the notebook runs the download script itself when it is rendered.

- `02_00_download_model_fits_from_zenodo.R` — downloads the saved model fits from Zenodo (instead of running the three fitting scripts below)
- `02_01_pike_2026_fit_bandit_models.R` — fits the model separately to sessions 1 and 2 for the N = 115 subjects with both sessions (for test-retest reliability)
- `02_01_pike_2026_fit_bandit_splithalf_models.R` — fits the model to first-half/second-half trials within each session, for the same N = 115 subjects (for split-half reliability)
- `02_01_pike_2026_fit_bandit_fullsample.R` — fits the model (full-length and split-half) to the full N = 547 sample, since RMU doesn't require test-retest data
- [`02_02_pike_2026_bandit.html`](applied_example_pike/02_02_pike_2026_bandit.html) (source: `02_02_pike_2026_bandit.qmd`) — reads the saved fits from the three scripts above and reports/compares the RMU (via `gbtoolbox::rmu()`), test-retest, and split-half reliability estimates (it downloads the fits from Zenodo if they are missing; or run the three fitting scripts first, e.g. inside `bignardig/tidyverse461:v5`; render the notebook inside `bignardig/tidyverse461:v6`)

## Tutorials

Standalone worked tutorials, not tied to the paper's simulation studies. All three use `gbtoolbox::rmu()`, and each starts with instructions for cloning this repository (to get the `.qmd` source and data), a code chunk that installs any missing R packages, and instructions for installing a Stan backend (`cmdstanr` or `rstan`):

- [`tutorial_calculating_rmu_gonogo.html`](tutorial_calculating_rmu_gonogo.html) (source: `tutorial_calculating_rmu_gonogo.qmd`) — calculates RMU reliability for the `d'` parameter of a signal-detection model fit to go/no-go task data ([Hedge, Powell & Sumner, 2018](https://link.springer.com/article/10.3758/s13428-017-0935-1); data in `data/osf_hedge_cwzds/`), both from a matrix of posterior draws and by passing the fitted `brms` model to `rmu()` directly, comparing against test-retest, split-half, and empirical reliability
- [`tutorial_rmu_sum_score_reliability.html`](tutorial_rmu_sum_score_reliability.html) (source: `tutorial_rmu_sum_score_reliability.qmd`) — demonstrates RMU for estimating mean/sum score reliability using a simple multilevel simulation (repeated length measurements), again showing both the fitted-`brms`-model and the manual posterior-draw-matrix routes into `rmu()`
- [`tutorial_calculating_rmu_bandit.html`](tutorial_calculating_rmu_bandit.html) (source: `tutorial_calculating_rmu_bandit.qmd`) — calculates RMU reliability for a reinforcement-learning (fluctuating bandit) task fit hierarchically with `hBayesDM::bandit4arm_4par()`, both manually from posterior draws and automatically via `rmu()`

PDF versions of each tutorial (`tutorial_*.pdf`) are rendered from the same `.qmd` sources with `quarto render <file>.qmd --to typst` inside `bignardig/tidyverse461:v6` (see `dev/99_test_tutorials.txt` for the commands used).

## Data sources and licences

The code in this repository is released under the MIT licence (see `LICENSE`). The third-party datasets in `data/` are redistributed unchanged for reproducibility and are **not** covered by the MIT licence. They remain the property of their original authors, and you should cite the original sources if you use them:

- `data/pike_2026/`: data and Stan models from Pike, A. C., … Roiser, J. P. (2026). The recoverability, reliability, and generalizability of reward processing parameters and relation to mental health symptoms. *Psychological Medicine*, 56, e238. [doi:10.1017/S0033291726105340](https://doi.org/10.1017/S0033291726105340). Downloaded from OSF ([data](https://osf.io/kde4b/), [models](https://osf.io/p648q/)) and licensed [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/).
- `data/osf_hedge_cwzds/`: go/no-go data from Hedge, C., Powell, G., & Sumner, P. (2018). The reliability paradox: Why robust cognitive tasks do not produce reliable individual differences. *Behavior Research Methods*, 50, 1166–1186. [doi:10.3758/s13428-017-0935-1](https://doi.org/10.3758/s13428-017-0935-1). Downloaded from [osf.io/cwzds](https://osf.io/cwzds/). No licence is specified there.

## Citation

If you use this code, please cite the preprint above. Citation metadata is in `CITATION.cff`, and the Zenodo archive metadata is in `.zenodo.json`.

## Helpful terminal commands

docker run --rm -it --name bandit_fullsample \
  --user rstudio \
  -v /home/giaco:/home/rstudio \
  -w "/home/rstudio${PWD#/home/giaco}" \
  bignardig/tidyverse461:v5 \
  Rscript 02_01_pike_2026_fit_bandit_fullsample.R


## Helpful SLURM commands

See all completed jobs last 30 days 

```{bash}
sacct -S now-30days --name=study3_array_320trials --format=JobID,JobName,State,ExitCode,Elapsed,AllocCPUS

sacct -S now-30days --name=study3_array --format=JobID,JobName%25,State,Elapsed,ReqMem,MaxRSS%12 --units=G | grep "COMPLETED" | grep "batch"
Command to sync data from hpc:  

rsync -avzP k...@create:/users/k.../8_bayes_reliability/results/ /home/giaco/Downloads/hpc_results/

rsync -av --ignore-existing ~/Downloads/hpc_results/ ~/GitHub/8_bayes_reliability/results/
```