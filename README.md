# SOC dynamics based on crop biomass

R scripts that simulate maize growth from daily weather data and use the resulting biomass to drive a two-pool soil organic carbon (SOC) model. The project covers ten years (2001–2010) and includes an uncertainty and sensitivity analysis and a +2 °C warming scenario.

```
daily weather ──> maize growth model ──> annual biomass ──> ICBM soil carbon model ──> SOC over time
                                         (total, stover, root)
```

## Repository contents

| File | Purpose |
|---|---|
| `1_function_crop.R` | Defines `function_maizemodel_partition()`, the daily maize model |
| `2_biomass_10years.R` | Loads the weather, sets the crop parameters and simulates biomass for each year |
| `3_function_SOC.R` | Defines `function_SOC()` and plots SOC from total, stover and root biomass |
| `4_uncertainty_sensitivity_analysis.R` | Runs 1,000 simulations with random SOC parameters |
| `5_impact_increased_temp.R` | Repeats the simulation with temperatures raised by 2 °C and compares SOC |
| `weather_all_sites_all_years.csv` | Daily weather for 80 sites, 2001–2010 |
| `SOC dynamics based on crop biomass.Rproj` | RStudio project file |

`Readme1.txt` and `Readme2.txt` are older notes. They use previous script names (`Proj_1a.R` and so on) and mention PDF reports that are not in this repository.

## Requirements

- R (tested with 4.3.3)
- ggplot2 (tested with 3.4.4)

```r
install.packages("ggplot2")
```

## Getting started

1. Clone the repository:

   ```bash
   git clone https://github.com/AhmadShahnewaz/SOC_cropbiomass.git
   ```

2. Open the `.Rproj` file in RStudio, which sets the working directory for you.

3. Scripts 2, 4 and 5 call `setwd()` with a path on the author's computer. **Delete or comment out that line in all three**, or the scripts will stop with an error.

4. Run the analysis you want:

   ```r
   # Uncertainty and sensitivity analysis
   source("4_uncertainty_sensitivity_analysis.R", echo = TRUE)

   # Warming scenario
   source("5_impact_increased_temp.R", echo = TRUE)
   ```

Scripts 4 and 5 each source scripts 1–3, so you don't need to run those first. `echo = TRUE` matters: without it, `source()` does not display the ggplot figures.

To run only the base model:

```r
source("2_biomass_10years.R")               # also sources script 1
source("3_function_SOC.R", echo = TRUE)     # needs `biomass` from script 2
```

Scripts 1, 4 and 5 begin with `rm(list = ls())`, and script 2 sources script 1, so running any script except 3 clears your R workspace.

### Saved files

| File | Created by |
|---|---|
| `combined_biomass_plot.png` | Script 2, and therefore also 4 and 5 |
| `SOC comparison plot.png` | Script 5 |

All other figures appear in the plot window, or in `Rplots.pdf` when run with `Rscript`.

## Weather data

| Column | Description |
|---|---|
| `idsite` | Site identifier |
| `GPSlatitude`, `GPSlongitude` | Site coordinates (38 to 60° N, 9° W to 27° E) |
| `year`, `day` | Year and day of year |
| `I` | Solar radiation (MJ m⁻² day⁻¹, inferred from the model's units) |
| `Tmax`, `Tmin` | Daily maximum and minimum temperature (°C) |

The scripts use site 1 (38° N, 7° W). To use another site, change `idsite == 1` in `2_biomass_10years.R`.

The file contains 123 values of `-99` in column `I`, which appear to mark missing data. The scripts do not filter them. For site 1 they fall after crop maturity and do not affect the results, but check for them before using another site.

## Models

### Maize growth

The model runs in daily steps from sowing:

- **Thermal time** adds up mean daily temperature above `Tbase`.
- **Biomass** grows by `RUE * (1 - exp(-K * LAI)) * I` until thermal time passes `TTM`.
- **Leaf area index (LAI)** follows logistic growth until thermal time passes `TTL`.

| Phase | Stover | Grain | Roots |
|---|---|---|---|
| Up to `TTL` | 79% | 1% | 20% |
| `TTL` to `TTM` | 0% | 99% | 1% |

| Parameter | Value | Meaning |
|---|---|---|
| `Tbase` | 7.0 °C | Base temperature for growth |
| `RUEmax` | 1.85 g MJ⁻¹ | Radiation use efficiency |
| `K` | 0.7 | Light extinction coefficient |
| `alpha` | 0.00243 (°C day)⁻¹ | Relative rate of LAI increase |
| `LAImax` | 7.0 m² m⁻² | Maximum LAI |
| `TTL` | 700 °C day | Thermal time at the end of leaf growth |
| `TTM` | 1200 °C day | Thermal time at maturity |
| `sdate` | 1 | Sowing day of year |

### Soil organic carbon (ICBM)

Carbon moves from a young pool (Y) to an old pool (O), solved with the Euler method in one-year steps. Both pools start at zero.

```
dY/dt = input - k1 * Y
dO/dt = h * k1 * Y - k2 * O
SOC   = Y + O
```

| Parameter | Base value | Range in script 4 | Meaning |
|---|---|---|---|
| `h` | 0.2 | 0.1–0.3 | Humification coefficient |
| `k1` | 0.8 yr⁻¹ | 0.6–1.0 | Decay rate of the young pool |
| `k2` | 0.05 yr⁻¹ | 0.03–0.07 | Decay rate of the old pool |

### Uncertainty and sensitivity

Script 4 draws `h`, `k1` and `k2` from uniform distributions with a fixed seed. It plots mean SOC with a 10th–90th percentile band, then the correlation of each parameter with SOC over time.

## Results

Output of the current code for site 1:

| | Base | +2 °C | Change |
|---|---|---|---|
| Mean annual total biomass | 3,378 | 3,084 | −8.7% |
| SOC from total biomass, year 9 | 8,762 | 8,059 | −8.0% |

Values are in g m⁻² as the model calculates them; see the note on carbon conversion below.

In the sensitivity analysis, `k1` has the strongest correlation with SOC early on (−0.89 in year 2). By year 9, `h` dominates (0.91) and `k2` remains weak (−0.13).

## Known limitations

- **Year 10 is missing, and 2001 is unused.** `function_SOC()` reads its input from index 2, so the first year of biomass is skipped and the last SOC value is `NA`. Using `IB[i - 1]` instead of `IB[i]` would fix both.
- **Stover and root SOC use the parameters for total biomass.** In `3_function_SOC.R` the function overwrites its `h`, `k1` and `k2` arguments with 0.2, 0.8 and 0.05, so the separate values passed for stover and roots have no effect. Script 5 is affected too. Script 4 defines its own version without this problem.
- **Biomass is not converted to carbon.** SOC is labelled g C m⁻², but biomass enters the soil model without a carbon fraction.
- **All biomass enters the soil in the "total" case**, including grain that would normally be harvested.
- **Warming affects only the crop.** Decay rates stay the same in the +2 °C scenario.
- **Yearly biomass plots are not saved.** Script 2 opens each `biomass_plot_<year>.png` after drawing the plot, so no file is written.

## Author

[Ahmad Shahnewaz](https://github.com/AhmadShahnewaz)

## License

This repository does not currently include a license.
