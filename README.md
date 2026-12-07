# tunawave

Data and R code for:

> **Prey supply regulates transient benefits of warming in a marine top predator**
> Daniel Ottmann, Diego Álvarez-Berastegui, Øyvind Fiksen, Mélanie Juza, Rosa Balbín, Patricia Reglero
> *(manuscript under review; full citation and DOI will be added on publication)*

This repository contains a mechanistic, individual-based model of the survival of Atlantic bluefin tuna (*Thunnus thynnus*) from egg to flexion larva in the Balearic Islands spawning ground (NW Mediterranean). It also contains the input data and the scripts used to simulate the effects of warming, marine heatwaves (MHWs) and prey availability on survival. The model is run with:

- the daily sea-surface temperature (SST) climatology for 1982–2025, shifted by −2 °C, 0 °C and +2 °C, under five prey-availability scenarios;
- observed daily SST for each year from 1982 to 2025, and SST downscaled from CMIP6 projections (SSP1-2.6, SSP2-4.5, SSP3-7.0, SSP5-8.5) for 2026–2100, with or without an added 10-day MHW;
- the SST climatology with a +2 °C MHW lasting 5 or 10 days, placed at onset dates 5 days apart through the spawning season.

---

## Model background

The model builds on earlier published work:

- Reglero et al. (2018) *Proc. R. Soc. B* 285: 20171405. Temperature-dependent egg and larval development of bluefin tuna.
- Fiksen & Reglero (2021) *Ecology* 103: e03568. The core larval growth, gut-dynamics and survival model.
- Ottmann et al. (2023) *Limnol. Oceanogr.* 68: 2457–2470 ([doi:10.1002/lno.12465](https://aslopubs.onlinelibrary.wiley.com/doi/10.1002/lno.12465)). Added the light-field, mesopelagic-predator and invertebrate-predator modules. **This is the main published reference for the model.** The setup in this repository extends it.

Short summary: one egg is released every hour of the year and followed until it reaches flexion (0.77 mg dry weight) or dies. Eggs hatch only above 18 °C. Feeding larvae grow from 0.018 mg DW according to temperature, prey density (nauplii, copepods, cladocerans) and gut dynamics. Mortality is size-dependent (McGurk-type) and also includes predation by *Pelagia noctiluca* ephyrae on eggs and pre-flexion larvae. **Fitness** is the probability of surviving from spawning to flexion. Summed over the spawning season, it gives the integrated survival index used for the interannual projections.

Settings used in this study:

| Setting | Value |
|---|---|
| Mesopelagic (myctophid) predation | switched off (`myctophid_scalar <- 0`) |
| Invertebrate (*P. noctiluca*) predation | switched on (`invertebrate_scalar <- 1`) |
| Background (McGurk) mortality scaling | 0.9 (sensitivity runs at 0.85 and 0.95) |
| Baseline nauplii density | 2000 ind. m⁻³ |
| Prey scalars (nauplii, copepods, cladocerans) | 0.75, 1, 1.125, 1.25, 1.5 → *very low*, *low*, *moderate*, *high* and *very high* food |
| Temperature offsets (climatology runs) | −2, +0, +2 °C |
| Heatwaves | +2 °C for 5 or 10 days; onset at day 130–270 of the year, every 5 days |
| Location of the light field | 39.15° N, 2.93° E |

---

## Repository structure

```
tunawave/
├── tunawave.Rproj          # RStudio project (open this; all paths are relative to the project root)
├── R/                      # Model and analysis scripts (see below)
├── data/                   # Input data and intermediate model inputs
├── out/                    # Model outputs (.RData)
│   ├── scenarios/
│   │   ├── temperature+0/, temperature+2/, temperature-2/   # Climatology × food runs (mortality scale 0.9)
│   │   ├── mcgurck_sensitivity/85/, /95/                    # Same runs with mortality scale 0.85 / 0.95
│   │   └── heat_wave/5d/, /10d/                             # Heatwave-onset runs
│   └── loop/               # Integrated survival index per year (1982–2025 and 2026–2100)
└── plots/                  # Figures produced by the plotting scripts
    ├── scenarios/
    │   └── heat_waves/5d/, /10d/   # Per-onset panels, summary plots and animations
    └── *.png               # SST and interannual-projection figures
```

### Scripts (`R/`)

**Command scripts.** These are the entry points. Each one sets the parameters and then sources the modules.

| Script | Purpose | Approx. runtime |
|---|---|---|
| `command_module.R` | One model run on the SST climatology. Edit `food_scalar`, `test_run`, `temp_mod_label` and `background_mortality_scale` to set up the climatology × food × temperature runs and the mortality sensitivity runs. | ~2–5 min per run |
| `command_module_loop_heatwave.R` | Adds a +2 °C heatwave to the climatology at each onset date and runs the model for each one. Edit `food_scalar` and `window_length` (5 or 10 days). | several hours |
| `command_module_loop.R` | Runs the model once per year, for all five prey scalars. Set `ystart`/`yend` (1982–2025 historic or 2026–2100 projections), `scenario_choice` (`annual`, `historic_projections`, `ssp126`, `ssp245`, `ssp370`, `ssp585`) and `mhw` (adds a 10-day MHW in late August; projections only). | up to ~20 h per run |

**Model modules.** These are sourced by the command scripts.

| Script | Purpose | Main inputs → outputs |
|---|---|---|
| `lightfield_module.R` (+ `lightfield_functions.R`) | Builds an hourly, depth-resolved light field for one year from modelled surface irradiance, with optional moonlight and light attenuation. | `light_surf_2d_hour.RData`, `moon_sim_2021.RData`, `modeled_coeff_light_extinction_tuna.txt` → `light_field.RData`, `irradiance_df.RData` |
| `environmental_module.R` / `_loop.R` | Builds the hourly environment: temperature, nauplii, copepod and cladoceran densities, and *P. noctiluca* density. | SST files, `copeopods_fernandez.Rdata`, `invertebrate_data.RData` → `environmental_df.RData` |
| `myctophid_module.R` / `_loop.R` | Vertical position and density of mesopelagic predators, driven by isolumes. Scaled to zero in this study. | `light_field.RData` → `myctophid_df.RData`, `max_myctophid_df.RData` |
| `fitness_module.R` / `_loop.R` | Core larval model: development, growth, gut dynamics, mortality and survival to flexion for each hourly spawning time. | `environmental_df.RData`, `myctophid_df.RData` → `out/.../master_df_*.RData` |

**Temperature data preparation**

| Script | Purpose |
|---|---|
| `heatwaves.R` | Reads the daily satellite SST for the Balearic spawning ground (1982–2025). Computes the daily climatology, the yearly series and the anomalies, and makes the SST figures. Sources `IPCC.R` and writes the regression-based historic projection. |
| `IPCC.R` | Downscales CMIP6 SST projections (SSP1-2.6 to SSP5-8.5, 2015–2100) to the spawning area. Applies the projected warming to the observed daily SST pattern, giving `temperature_projections_ssp*.Rdata`. Needs the raw CMIP6 NetCDF files (not included, see *Data sources*). |

**Plotting**

| Script | Produces |
|---|---|
| `plotting_module.R` | Seasonal survival curves by food scenario and temperature offset, plus the mortality sensitivity versions. |
| `plotting_module_heatwaves.R` | Per-onset survival panels, the integrated-survival change caused by MHW onset, and the animation frames (GIF/MP4). |
| `plotting_module_loop.R` | Interannual integrated survival, 1982–2100, for the historic and SSP runs with and without MHW. |

### Data (`data/`)

| File | Content |
|---|---|
| `daily_SST_MED_SST_L4_REP_OBSERVATIONS_010_021_MHW_ref1982-2021_1982-2025_TUNAWAVE_Balears.nc` | Daily satellite SST (Copernicus Marine product `SST_MED_SST_L4_REP_OBSERVATIONS_010_021`) for the Balearic spawning ground, 1982–2025, with MHW classification (reference period 1982–2021) |
| `temperature_data_mean_1982_2025*.Rdata`, `temperature_data_annual_1982_2025.Rdata` | Daily SST climatology and the per-year daily SST derived from the file above |
| `temperature_projections_historic.Rdata` | Climatology scaled by the linear historic warming trend |
| `temperature_projections_ssp126/245/370/585.Rdata`, `ssp_scenarios_annual_means.Rdata` | Downscaled CMIP6 projections, 2026–2100 |
| `copeopods_fernandez.Rdata` | Seasonal copepod abundance (Fernández de Puelles et al.) |
| `invertebrate_data.RData` | Seasonal *Pelagia noctiluca* ephyrae density |
| `light_surf_2d_hour.RData`, `sun_height_2d.bin`, `moon_sim_2021.RData` | Modelled surface irradiance, solar elevation and moonlight |
| `modeled_coeff_light_extinction_tuna.txt` | Light attenuation coefficients |
| `light_field.RData`, `irradiance_df.RData`, `environmental_df.RData`, `myctophid_df.RData`, `max_myctophid_df.RData` | Intermediate files written by the modules and overwritten on each run |

---

## Getting started

### 1. Clone with Git LFS

The `.RData` files are stored with [Git LFS](https://git-lfs.com/). Install Git LFS before cloning. Without it, the `.RData` files are small text pointers and `load()` fails.

```bash
git lfs install
git clone https://github.com/dottmann/tunawave.git
cd tunawave
git lfs pull
```

### 2. Install R packages

The code was developed in R (≥ 4.2) with RStudio. Required packages:

```r
install.packages(c(
  "tidyverse", "lubridate", "patchwork", "ggthemes", "scales", "viridis",
  "mgcv", "suncalc", "gggibbous", "here", "cubelyr", "beepr",
  "ncdf4", "reshape2", "zoo", "rstudioapi",
  "gifski", "magick", "cowplot"
))
```

### 3. Run the model

Open `tunawave.Rproj` so that the working directory is the project root, then run one of the command scripts:

```r
source("R/command_module.R")                # one climatology run
source("R/command_module_loop_heatwave.R")  # heatwave-onset experiment
source("R/command_module_loop.R")           # interannual historic / SSP runs
```

Parameters are set by editing the variables at the top of each command script. The comments in each script list the allowed values. Outputs go to `out/`, and the plotting scripts read from there.

Notes:
- The modules exchange data through files in `data/` (`light_field.RData`, `environmental_df.RData`, …), so run them in the order the command scripts use.
- `command_module_loop_heatwave.R` writes the heatwave-modified environment to `data/environmental_df.RData`. Re-run `environmental_module.R` (e.g. through `command_module.R`) before any other experiment to restore the baseline environment.
- `heatwaves.R` and `IPCC.R` use `rstudioapi` to set the working directory and must be run from RStudio. `IPCC.R` also needs local copies of the CMIP6 files. The processed outputs are already in `data/`, so these two scripts only need to be re-run to rebuild the temperature inputs.

---

## Figures

Mapping between repository outputs and the manuscript figures (numbering as in the current draft):

| Manuscript | File | Script |
|---|---|---|
| Fig. 1a: daily SST, 1982–2025 | `plots/mean_sst.png` | `heatwaves.R` |
| Fig. 1b: historic and projected SST, May–August | `plots/sst_ineranual_trend_projections.png` | `heatwaves.R` |
| Fig. S1: yearly SST and MHWs | `plots/sst_by_year.png`, `plots/sst_anomaly_by_year.png` | `heatwaves.R` |
| Fig. 2: seasonal survival × food × temperature | `plots/scenarios/fitness_plot_low_mid_high_temperature_scenarios_free_scale.png` | `plotting_module.R` |
| Figs. S7–S8: mortality sensitivity (0.85, 0.95) | `plots/scenarios/..._mcgurck85.png`, `..._mcgurck95.png` | `plotting_module.R` |
| Fig. 3, Fig. S2: effect of 10-day MHW onset | `plots/scenarios/heat_waves/10d/fitness_change_heatwave_10d_sm.png` | `plotting_module_heatwaves.R` |
| Fig. S3: effect of 5-day MHW onset | `plots/scenarios/heat_waves/5d/fitness_change_heatwave_5d_sm.png` | `plotting_module_heatwaves.R` |
| Fig. 4, Figs. S4–S6: interannual integrated survival, 1982–2100 | `plots/fitness_index_permut_naup_2000_1982_2100*.png` | `plotting_module_loop.R` |
| Animations 1 and 2: moving 10-day and 5-day MHW | `plots/scenarios/heat_waves/10d/animation.gif`, `.../5d/animation.gif` (+ `.mp4`) | `plotting_module_heatwaves.R` |

---

## Data sources

- **Observed SST:** Copernicus Marine Service, Mediterranean Sea high-resolution L4 SST reprocessed product (`SST_MED_SST_L4_REP_OBSERVATIONS_010_021`), extracted for the Balearic spawning ground and provided by M. Juza (SOCIB).
- **Projected SST:** CMIP6 projections from the [Copernicus Climate Data Store](https://cds.climate.copernicus.eu/datasets/projections-cmip6).
- **Zooplankton prey:** Fernández de Puelles et al. (2007, 2023); Uye (1982); Berggreen et al. (1988).
- **Surface irradiance and light field:** light model by S. Connan et al., processed with functions by T. Langbehn (University of Bergen).

## Authors and contact

Model code: **Daniel Ottmann** (IEO-CSIC, Centre Oceanogràfic de les Balears), with contributions from **Øyvind Fiksen** and **Tom Langbehn** (University of Bergen).
Contact: daniel.ottmann.riera@gmail.com · ORCID [0000-0002-8955-1946](https://orcid.org/0000-0002-8955-1946)

## Citation

If you use this code or data, please cite the article above (reference to be updated on publication) and Ottmann et al. (2023), *Limnology and Oceanography*, doi:10.1002/lno.12465.

## License

*To be added.*
