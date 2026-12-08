# Health insurance, HIV status, and cervical cancer screening

Reproducible code for three Demographic and Health Surveys: Ethiopia 2024, Zambia 2024, and Rwanda 2025. Each country is fit on its own. The outcome is lifetime cervical cancer screening, the exposure is current health insurance, and laboratory HIV status is the effect modifier.

The scripts follow the methods section in order. Running `run_all.R` writes the tables and the two figures in the thesis, plus the three appendix flowcharts. Ages are 30-49 years in both HIV groups. Ethiopia, Zambia, and Rwanda are fit separately. There is no forest plot and no relative excess risk due to interaction.

## Data

The survey microdata are not in this repository. The DHS Program does not allow those files to be redistributed. Request them at [The DHS Program](https://dhsprogram.com) and place them in `data/raw`, or set `DHS_RAW_DIR` to the folder that already holds them.

| Survey        | Interview  | HIV test   | Cluster geography |
| ------------- | ---------- | ---------- | ----------------- |
| Ethiopia 2024 | `ETIR8AFL` | `ETAR8AFL` | `ETGE8AFL`        |
| Zambia 2024   | `ZMIR81FL` | `ZMAR81FL` | `ZMGE81FL`        |
| Rwanda 2025   | `RWIR91FL` | `RWAR91FL` | `RWGE91FL`        |

`.rds` files (as saved by `rdhs`), Stata `.dta` files, and a GPS `.shp` are accepted. The geography file names the subnational region of each cluster and places the clusters on the maps.

Files written under `data/derived/` are still individual records. Do not commit or post them.

Region outlines for Figure 2 are downloaded on the first run from [geoBoundaries](https://www.geoboundaries.org) into `data/boundaries/`. The first-level boundaries are pinned to commit `9469f09`. Country outlines come from Natural Earth through `rnaturalearth`.

The appendix flowcharts are drawn by Python.

```sh
python -m pip install matplotlib pillow numpy
```

## How to run

R 4.5 or later. The manuscript used R 4.5.3. Times New Roman must be installed; the figures use it.

```r
install.packages(c(
  "haven", "survey", "ggplot2", "patchwork", "sf", "dplyr",
  "rnaturalearth", "rnaturalearthdata", "ggspatial", "cowplot",
  "ragg", "png"
))
```

| Package           | Version |
| ----------------- | ------- |
| cowplot           | 1.2.0   |
| dplyr             | 1.2.1   |
| ggplot2           | 4.0.2   |
| ggspatial         | 1.1.10  |
| haven             | 2.5.5   |
| patchwork         | 1.3.2   |
| png               | 0.1.9   |
| ragg              | 1.5.2   |
| rnaturalearth     | 1.2.0   |
| rnaturalearthdata | 1.0.0   |
| sf                | 1.1.0   |
| survey            | 4.5     |

From this folder:

```r
# If the files are not in data/raw:
Sys.setenv(DHS_RAW_DIR = "path/to/the/survey/files")
source("run_all.R")
```

Or from a shell:

```sh
Rscript run_all.R
```

## What each script does

`R/01_setup.R` is sourced by the other scripts. It sets file names, the age rule, and the survey options. Tables go in `outputs/tables/`. Figures go in `outputs/figures/` as PDF and TIFF.

| Script                       | Manuscript section              | Output                                                                 |
| ---------------------------- | ------------------------------- | ---------------------------------------------------------------------- |
| `R/02_link_surveys.R`        | 2.1, interview linked to HIV    | `data/derived/linked_interviews.rds`                                   |
| `R/03_analytic_sample.R`     | 2.2 and 2.3, sample, covariates | `data/derived/analytic_sample.rds`                                     |
| `R/04_participant_flow.R`    | Appendix flow counts            | `participant_flow.csv` and `country_flow_counts.csv`                   |
| `R/05_table1.R`              | Tables 1 to 3                   | `table1_ethiopia.csv`, `table2_zambia.csv`, `table3_rwanda.csv`        |
| `R/06_prevalence.R`          | Section 3.2 and Figure 1        | `screening_prevalence.csv`                                             |
| `R/07_regions.R`             | Section 3.3                     | `regional_prevalence.csv`                                              |
| `R/08_association.R`         | Section 3.4, all women          | `insurance_association.csv`                                            |
| `R/09_effect_modification.R` | Table 4                         | `table4_pr_pd_emm.csv`                                                 |
| `R/10_figure1_flowchart.R`   | Appendix A                      | `appendix_flow_ethiopia`, `appendix_flow_zambia`, `appendix_flow_rwanda` |
| `R/11_figure2_prevalence.R`  | Figure 1                        | `figure1_country_screening`                                            |
| `R/12_figure3_maps.R`        | Figure 2                        | `figure2_region`                                                       |

Figure 1 is a PDF, a PNG, and an LZW TIFF. Figure 2 is a PDF, a PNG, and an LZW TIFF at 400 dpi. The appendix figures are PNG and TIFF. Figure 1 prints the country percentages rounded to one decimal, with no error bars.

## Where the manuscript is brief

The methods describe the following in words. The code uses these definitions.

- HIV result `hiv03`: 0 negative, 1 positive. Other codes are excluded.
- Insurance `v481`: 0 no, 1 yes.
- Screening `v484b`: 1 is screened. 0 (no) and 8 (don't know) are not screened.
- Age `v012`. Both HIV groups are ages 30-49 years. The age rule is applied after a laboratory HIV result.
- HIV sampling weight `hiv05`, divided by 1,000,000, as the DHS recode stores it.
- Cluster `v001` and stratum `v022`, both nested in country. A stratum with one cluster uses `options(survey.lonely.psu = "adjust")`.
- Covariates: age in five-year bands (reference 30-34 in the models), education `v106`, wealth `v190`, residence `v025`, marital status `v501` (codes 1 and 2 are the current union), parity `v201` (0, 1-2, 3-4, 5 or more), weekly newspaper, radio, or television (`v157`, `v158`, `v159` codes 2 or 3), and distance to a facility `v467d` (1 is a big problem).
- Prevalence ratios are modified Poisson models (`svyglm`, quasipoisson, log link). Prevalence differences are survey-weighted linear models, reported in percentage points. Intervals use 1.96 design-based standard errors. Ratio intervals use a hyphen. Difference intervals use the word "to".
- Model 1 is insurance alone. Model 2 adds the covariates, and inside the modification model those covariate associations can differ by HIV status. The ratio of prevalence ratios is the prevalence ratio among women living with HIV divided by the ratio among women without HIV. The difference of prevalence differences is the same contrast on the additive scale.
- Regions are the `ADM1` units on the GPS file, joined by cluster number. On the maps, a region is drawn with its geoBoundaries outline when the survey regions and the official units match one to one (Zambia, Rwanda). Otherwise (Ethiopia), each region is drawn as the Voronoi cells of its clusters, clipped to the national border. A region with fewer than 20 women would be left unshaded; none is that small.

## Citation

If you use this code, cite the paper and acknowledge the Demographic and Health Surveys. Send a copy of the published article to [references@dhsprogram.com](mailto:references@dhsprogram.com), as the DHS data-use terms require.
