# The Moral Mechanism of Norms and Political Polarization
## Supplementary code documentation

This repository provides all necessary files and scripts to implement our model simulations and data analysis. The mathematical or theoretical principles of the model is described in the paper supplement. This repository includes:

- the agent-based model code
- scripts to simulate this model
- scripts to process the raw data
- scripts to reproduce plots reported in the paper

The pipeline has three stages:

1. **Simulation** (`sim-pack-full-model/`, `sim-pack-sample/`): runs the model using Netlogo and writes raw per-tick and per-sim outputs.
2. **Data processing** (`data-processing/`): turns the raw outputs into the analysis dataset (`data/turtle_cluster.parquet`).
3. **Analysis** (`analysis/`): produces reported figures.

Note, as the data used to initialize agent moral values is not sharable, we provide the code we used to generate our model data (`sim-pack-full-model/`) for transparrency 
as well as a sample simulation pipeline (`sim-pack-sample/`) that uses a sharable random sample of 4,000 responses (2,000 from each identity group; in `data/sample_mf_generation_data.RData`) to allow the full pipeline to run. 

---

## Requirements

- **R** (≥ 4.4) with:
  - simulation: `extraDistr`, `data.table`
  - data processing: `data.table`, `stringr`, `igraph`, `arrow`
  - analysis: `arrow`, `data.table`, `tidyverse`, `ggstatsplot`, `ggrepel`,
    `ggalluvial`, `ggridges`, `patchwork`, `ggradar`, `ggh4x`, `scales`, `rlang`
- **Java JDK** 17+ (the reported runs used JDK 22): required to simulate the NetLogo model.
- **csvkit** (`csvstack`): used to combine the raw CSVs (install in the terminal using `pip install csvkit`).

---

## Local vs. cluster (`RUN_MODE`)

We originally ran all simulations on a SGE computing cluster and provide the scripts used. We also provide the same scripts to run locally. 
The mode is set by the `RUN_MODE` environment variable in the main job script of each stage: `local` (default) or `remote`.
The job scripts export and each stage's `*_setup.R` reads to choose the working directory and R library location.

---
## How to run the pipeline

A couple of general things to note:

1. Each subprocess is self-contained within its subdirectory and should be run from that subdirectory. 
2. All file paths are relative. All instructions below assume you start in the main directory.
3. Scripts ending with `_setup.R` includes specifying library locations etc. for remote runs, make sure to check these before a local or remote run. 
4. The analysis scripts relies on the data being in its provided `.parquet` file format.

---

## 1. Simulation pipeline

### Sample pack

Uses the shared sampled MF data to initialize agent moral values.

In the terminal, run the following:

```sh
cd sim-pack-sample
sh sample_sim_run_local.sh            # fresh run (all sims)
```

If the simulation pipeline is interrupted, to not overwrite existing samples run the following from the `sim-pack-sample` directory:

```sh
sh sample_sim_continue_run_local.sh   # resume / fill only missing sims
```
Outputs are written to `sim-pack-sample/outputs/`.

These job scripts are **self-healing**: each sim runs under a timeout so an errored or
hung sim can't stall the batch, any sim that is
missing entirely or short on ticks is automatically re-run after the first pass, repeating until every sim is
complete (or `MAX_PASSES` is reached). Adjust `SIM_TIMEOUT` / `MAX_PASSES` at the top
of the job script.

### Full model

Requires the full Moral Foundations Questionnaire dataset, `mf_generation_data.RData`, which is not shared. This pipeline produces 300 simulations × 201
ticks (iterations).

To run locally:

```sh
cd sim-pack-full-model
sh sim_run_local.sh            # fresh run (all sims)
sh sim_continue_run_local.sh   # resume / fill only missing sims
```
Cluster: `qsub sim_job.sh`. Output is written to `sim-pack-full-model/outputs/`.

Locally and remotely, the full-model runners use the same self-healing loop as the sample pack.

---

## 2. Data processing

```sh
cd data-processing
sh processing_run_local.sh
```
Cluster: `qsub processing_job.sh`.

Reads the raw simulation output, writes intermediate stages to `data-processing/intermediate-data/`, and writes the final `data/turtle_cluster.parquet`. Note, these intermediate outputs are not shared but the subdirectory is included for the purpose of running the code.

---

## 3. Analysis

Open `analysis/pub_analysis.Rproj` in RStudio (working directory becomes `analysis/`).
Each figure script sets a `script <- "..."` name and then sources a setup file, which
loads the data and shared plotting helpers:

- `support-functions/local_full_setup.R`: full local run (default)
- `support-functions/local_setup.R`: quick run on a small data subset
- `support-functions/remote_setup.R`: full remote run

Switch environment by editing the `source(...)` line at the top of the script.
Figures are written to `analysis/figures/`.

---

## Data availability

- `data/` holds **only the final shared datasets**.
- The large final dataset `data/turtle_cluster.parquet` (~3 GB) is hosted at **[Zenodo/OSF DOI — TBC]** and is not stored in git due to exceeding size limits. Upload it to the `data/` subdirectory to run the analysis pipeline.
- Intermediate stages (`data-processing/intermediate-data/`, the simulation
  `outputs/` folders) are **regenerated by the scripts** and are not distributed.
- The full Moral Foundations data is not distributed; the sample pack
  uses a shared sample.

---

## Implementation notes

### Agent moral-foundation sampling and identity-imbalance headroom
Each simulation instantiates approx. `N = round((2·world + 1)^2 · density / 100)` agents and assigns each a political identity by an independent uniform draw, so the
liberal/conservative split varies around 50:50 rather than being exactly even.
Agents' moral  values are drawn (without replacement per simulation) from an empirical respondent pool, separately for each identity. 
To guarantee enough moral values to sample, the number of responses drawn per identity is purposely over-sized:

- **Full model (`sim-pack-full-model/`):** `N` per identity. In the original simulations we left headroom for up to a 100% imbalance (enough even if every agent were the same identity), feasible because the full respondent pool is large.
- **Sample (`sim-pack-sample/`):** `0.75 · N` per identity. For the smaller sampled dataset, we reduced the headroom to up to a 75% imbalance as to not sample more agents than there are values.

This affects only how many respondent rows are sampled to seed agents, not the model dynamics.

### Study labelling
The simulation pipeline simulates both Study 1 and 2 (see `generate_params.R`) with an adaptable simulation sample size (N): 
Simulations `1 … N/2` are **Study 1** and `N/2 + 1 … N` are **Study 2**. 
The reported run uses `N = 300`. 
In data processing and analysis scripts, we have, therefore, created labels using a non-adaptable sample size, i.e., Study 1 are samples <= 150 and Study samples are samples > 150. Make sure to change this before running the data processing and analysis scripts on any smaller number of simulations.

### Processing your own simulations
By default, the data processing pipeline looks for data in the `sim-pack-full-model/outputs` subdirectory. You can change this to the sample subdirectory by including `DATASET=sample` when running the job data processing job. 
Note, also that if you run this pipeline on your own simulations from `sim-pack-sample`, this will overwrite the existing data file, if you have downloaded it.

---

## Moral Disengagement empirical data and analysis
The data and script to run our secondary data analaysis to validate the moral disengagement prediction in our model is provided in the `MD-validation` subdirectory.