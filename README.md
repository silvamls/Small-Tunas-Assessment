# Small-Tunas-Assessment

Data, R scripts and Stock Synthesis 3 (SS3) models for the manuscript:

> Silva, M.L.S., Andrade, H.A., Frédou, T., Soares, A.P.C., Cardoso, L.G., Silva, G.B., Frédou, F.L. *Assessment of Small Tuna Fisheries in the Southwestern Atlantic from the Perspective of Data Reconstruction for Data-Limited Fisheries*. Submitted to *Fisheries Research*.

The repository holds everything needed to reproduce the assessments: life-history inputs, reconstructed catch and length compositions, the SS3 input files for every scenario, and the outputs used in the tables and figures of the manuscript.

---

## Species

| Code | Common name | Scientific name | Assessment period |
|------|-------------|-----------------|-------------------|
| BLF | Blackfin tuna | *Thunnus atlanticus* | 1962–2024 |
| BRS | Serra Spanish mackerel | *Scomberomorus brasiliensis* | 1950–2024 |
| DOL | Common dolphinfish | *Coryphaena hippurus* | 1950–2024 |
| FRI | Frigate tuna | *Auxis thazard* | 1973–2022 |
| KGM | King mackerel | *Scomberomorus cavalla* | 1950–2024 |
| LTA | Little tunny | *Euthynnus alletteratus* | 1966–2024 |
| WAH | Wahoo | *Acanthocybium solandri* | 1967–2024 |

## Workflow

The main script (`SmallTunas_StockAssessment_SouthwestAtlantic.R`) runs the whole analysis in order:

1. **Life-history parameters.** Reads the compiled literature database (`smt_lifehistory_final.xlsx`), summarizes growth (L∞, k, t0), natural mortality (M) and length at maturity (L50) by species, and selects the set of parameters used in SS3 (`smtlh_ss.csv`, `ss_final_input_lh.csv`). Steepness (h) comes from FishLife.
2. **Catch.** Reads the reconstructed catch series (`smtct.csv`, built from the Brazilian marine catch reconstruction published by the Ministry of Fisheries and Aquaculture, MPA) and writes one catch file per species (`*_catch_base.csv`).
3. **Length compositions.** Builds the three types of length composition used in the scenarios from the observed frequencies (`smt_freq_obs.csv`), the reconstructed mean lengths (`smt_mean_pred.csv`) and the simulated length distributions (`smt_dist_sim.csv`; Silva et al., 2025):
   - `*_length_obs.csv`: observed length compositions only (**Obs**, used in the Base scenario);
   - `*_length_obspred.csv`: predicted compositions only for years with an observed mean length (**ObsPred**);
   - `*_length_pred.csv`: predicted compositions for all years (**Pred**).
4. **SS3 models.** Writes the SS3 input files (starter, control, data and forecast) for each species and scenario from the templates in `SS3/input/`, runs SS3 and reads the results with `r4ss`.
5. **Outputs and diagnostics.** Collects parameter estimates, convergence checks, management reference points with multivariate lognormal (MVLN) confidence intervals, sensitivity plots, Kobe plots and likelihood profiles (`r4ss`, `ss3diags`).

`Correcao_Tabela4_MVLN_Retrospectiva.R` recomputes the terminal-year status table (F/FMSY and SSB/SSBMSY with confidence intervals) directly from each model's `ss_summary.sso`, and contains the code for retrospective analysis (Mohn's ρ).

## Scenarios

Each species has one Base model and eight alternative runs (63 models in total; the DOL MHigher run did not produce a model folder). Folder names in `SS3/scenarios/` follow the pattern:

```
<SPECIES>_<Scenario>_<first year>_<last year>_<Length type>_Variable_AT-SW_<Parameter group>_<Selectivity>
```

for example `KGM_SteepLow_1950_2024_Obs_Variable_AT-SW_Steepness_Logistic`. Selectivity is logistic for all species except BRS (dome-shaped).

| Scenario | What changes relative to Base |
|----------|-------------------------------|
| Base | Reconstructed catch; observed length compositions (Obs); central life-history values |
| MLower / MHigher | Natural mortality at the lower / upper end of the literature range |
| SteepLow / SteepHigh | Steepness h −15% / +15% (0.585 / 0.792 for the scombrids; 0.570 / 0.771 for DOL) |
| SelLower / SelHigher | Different starting values for the selectivity parameters |
| Length_type Obspred (ObsPred) | Predicted length compositions only for years with an observed mean length |
| Length_type Pred | Predicted length compositions for all years |

## Repository structure

```
Small-Tunas-Assessment/
├── README.md
├── SmallTunas_StockAssessment_SouthwestAtlantic.R   # main script (full analysis)
├── Correcao_Tabela4_MVLN_Retrospectiva.R            # status table with MVLN CIs + retrospective analysis
│
├── smt_lifehistory_final.xlsx      # life-history database compiled from the literature
├── smtlh_ss.csv                    # life-history parameters selected for SS3
├── ss_final_input_lh.csv           # final life-history inputs by species
├── smtct.csv                       # reconstructed catch (MPA), all species
├── smt_freq_obs.csv                # observed length frequencies
├── smt_mean_pred.csv               # reconstructed mean lengths
├── smt_dist_sim.csv                # simulated length distributions
├── <SPP>_catch_base.csv            # catch input by species
├── <SPP>_length_obs.csv            # length compositions, Obs
├── <SPP>_length_obspred.csv        # length compositions, ObsPred
├── <SPP>_length_pred.csv           # length compositions, Pred
│
├── SS3/
│   ├── input/                      # SS3 template files and executable
│   └── scenarios/<model>/          # inputs and main outputs of each model
│
├── ss_out.csv                      # convergence and fit summary of all models
├── ss_params_out.csv               # parameter estimates of all models
├── management_metrics_out_corrigido.csv     # terminal-year status, Base models
├── scenario_terminal_year_summary.csv       # terminal-year status, all scenarios (Table S1)
└── *.png                           # figures produced by the script
```

Files of each model kept in `SS3/scenarios/<model>/`:
`starter.ss`, `controlfile.ctl`, `datafile.dat`, `forecast.ss` (inputs); `ss3.par`, `Report.sso`, `ss_summary.sso`, `CompReport.sso`, `warning.sso` (outputs). The other SS3 files (`covar.sso`, `admodel.*`, `ParmTrace.sso`, `echoinput.sso`, etc.) are large and are regenerated when the model is run.

## How to reproduce

1. Install R (version 4.4.1 was used) and the packages:

   ```r
   install.packages(c("plyr", "dplyr", "tidyr", "purrr", "readxl", "writexl",
                      "ggplot2", "gridExtra", "foreach", "doParallel",
                      "lmerTest", "TropFishR", "remotes"))
   remotes::install_github("r4ss/r4ss")
   remotes::install_github("jabbamodel/ss3diags")
   remotes::install_github("James-Thorson-NOAA/FishLife")
   remotes::install_github("AdrianHordyk/LBSPR")
   ```

2. Download the SS3 executable, version 3.30.23.1, from the [Stock Synthesis releases](https://github.com/nmfs-ost/ss3-source-code/releases) and place it in `SS3/input/` (the Windows `ss3.exe` is already included).
3. Clone the repository and set the working directory in the script (`setwd(...)`, near the top) to the repository folder.
4. Run `SmallTunas_StockAssessment_SouthwestAtlantic.R`. Running all 63 models takes several hours; models run in parallel (`doParallel`).

The packages `keras` and `tensorflow` are loaded at the top of the script but are only needed for an exploratory LSTM catch-reconstruction section, which is commented out and was not used in the manuscript.

## Note on F/FMSY

In the SS3 starter files, fishing mortality is reported relative to FMSY (`F_std_units = 1`, `F_std_basis = 2`), so the `F_<year>` derived quantity is already F/FMSY. An earlier version of the script divided this value by FMSY a second time; this was corrected (sections marked `[CORRIGIDO]` in the script), and the corrected values are in `management_metrics_out_corrigido.csv`.

## Data sources

- **Catch:** reconstruction of Brazilian marine fisheries catch, Ministry of Fisheries and Aquaculture (MPA, 2026).
- **Length data:** ICCAT public database, REVIZEE Program, National Database of Tuna and Tuna-like Fisheries (BNDA), National Onboard Observer Program, Fisheries Landing Monitoring Project (PMDP) and Projeto Tubarão Azul.
- **Life history:** literature compilation (see the manuscript for references) and FishLife.

## Contact

Matheus Lourenço S. Silva — Programa de Pós-Graduação em Recursos Pesqueiros e Aquicultura (PGRPAq), Universidade Federal Rural de Pernambuco (UFRPE), Recife, Brazil.
