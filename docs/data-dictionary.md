# data-dictionary

## Raw data

### Datasheets_Entry_31052024.xlsx
Raw field datasheet from the 2024 survey of the SBE. There are two tabs `1_64` and `65_124`,
these correspond to the North and South blocks. `Plot`, `Line` and `O_N` need to be concatenated to give a unique ID. If `Species` is `NA` it was a new seedling that died between initial planting and census in 2011.

|variable                           |definition                        |
|:----------------------------------|:---------------------------------|
|`Date` | date measurement taken |
|`Recordedby`| name of recorder |
|`Measuredby`| name of measurer |
|`Plot `| plot number |
|`Line`| line number |
|`Number`| same as `po` in `SBE_compiled_dataFull.csv` - planting point on each line |
|`O_N`| `O` (old) or `N` (new), was the seedling planted before the 1<sup>st</sup> or 2<sup>nd</sup> census? (O = Seedlings planted before 1<sup>st</sup> Census, N = Seedlings planted before 2<sup>nd</sup> census and after 1<sup>st</sup> census) |
|`Species`| Specific epithet, without genus. The 16 planted species have unique specific epithets. |
|`Survival`| 1 or 0 |
|`HgtOld`| Height measurement from the previous survey. Included to help fieldworks find individual trees. |
|`Height`| Only recorded if height is < 5m |
|`Diam1`| Measure diameter of stem base at 5cm from the ground (to nearest mm)|
|`Diam2`| Will be identical to `Diam1` if dbh tape used. Callipers used up to 5 cm, `Diam2` is at a right-angle to the first measurement|
|`DBH1`| Measure diameter of stem at 130cm from the ground (to nearest mm)|
|`DBH2`| Will be identical to `DBH1` if dbh tape used. Callipers used up to 5 cm, `Diam2` is at a right-angle to the first measurement|
|`Comments`| - `Y` is used for bent and split stem seedlings <br/> - `X` is used for flat on the ground seedlings <br/> - `B` is used for seedlings with buttress <br/> - `R` is used for seedlings with ladder roots <br/> - `D` is used if there is damage at diameter at base  <br/> - `DB` is used if there is damage at DBH <br/> - `POMD=` is height of diameter measure if unable to get diameter at breast height <br/> - `POMB=` is height of DBH measure <br/> - `DX` is used if dead standing <br/> - `DY` is used if dead broken <br/> - `DZ` is used if dead missing <br/> - `patah` translates to broken |

### [SBE_compiled_data_2002-2024.xlsx](https://doi.org/10.5281/zenodo.10815814)
This dataset contains the data collected from a number of experiments that were conducted within the Sabah Biodiversity Experiment (SBE) project site located within the Malua Forest Reserve in Sabah, Malaysia between 2002–2024. The data collected are measurements taken from 16 species of Dipterocarpaceae seedlings that were planted within the project site. These measurements largely comprise of the diameters at base and breast height of the main stems (in mm), the height of the main stem (in mm), densiometer readings to determine canopy openness, and the level of herbivory experienced by seedlings.

|variable                           |definition                        |
|:----------------------------------|:---------------------------------|
|`pl` | Plot number |
|`li`| Line number within each plot |
|`po`| Planting point on each line |
|`location`| Plot location /  seedling tag |
|`plantingdate`| Date of planting |
|`surveydate`| Date of survey |
|`genus`| Genus of the seedling being measured |
|`species`| Species of the seedling being measured |
|`genus_species`| The genus and species of the seedling combined |
|`SpeciesMix`| Type of species mixture (refer to planting design booklet below) |
|`survival`| Did the seedling survive when measurements were being taken? Y or N  |
|`O.N`| Was the seedling planted before the 1<sup>st</sup> or 2<sup>nd</sup> census? (O = Seedlings planted before 1<sup>st</sup> Census, N = Seedlings planted before 2nd census and after 1<sup>st</sup> census) |
|`data_origin`| `full_measurement`, `intensive` or `climber`. The experiment or study that the measurement originated from |
|`sample`| The i<sup>th</sup> sample being measured for a given study  |
|`insectdamage`| Level of leaf damage inflicted by herbivorous insects |
|`mammaldamage`| Level of leaf damage inflicted by herbivorous mammals |
|`treefalldamage`| Type of shoot damage inflicted by falling trees or branches |
|`heightapex`| Measure to the tip of leader shoot (to nearest cm) |
|`diam1`| Measure diameter of stem base at 5cm from the ground (to nearest mm) |
|`diam2`| Same as `diam1` but at right-angle to the first measurement |
|`dbh1`| Measure diameter of stem at 130cm from the ground (to nearest mm) |
|`dbh2`| As with `dbh1`, but at right-angle to the first measurement |
|`DN`| Hemispherical densiometer measurements taken facing North |
|`DE`| Hemispherical densiometer measurement taken facing East |
|`DS`| Hemispherical densiometer measurement taken facing South |
|`DW`| Hemispherical densiometer measurement taken facing West |

### [DataGrowthSurvivalClean_v2.txt](https://doi.org/10.5281/zenodo.10701332)
Tab-separated seedling census data from the Danum Valley Conservation Area, Sabah, Malaysia, from 2004 to 2025. The experiment paired natural canopy gaps with nearby understorey plots. Each plot contained two subplots. [`00_combine-raw-data.R`](../code/scripts/00_combine-raw-data.R) uses subplot `A` for the old-growth forest data.

|variable                           |definition                        |
|:----------------------------------|:---------------------------------|
|`Block`| Block number (1–20), identifying a paired gap and understorey plot |
|`pid`| Plot identifier combining `Block` and `Canopy`, e.g. `1U` |
|`Survey.date`| Date of measurement (`DD/MM/YYYY`) |
|`Day`| Survey date stored as seconds since 1970-01-01 00:00 UTC |
|`Year`| Calendar year of the census |
|`Census`| Census number |
|`Canopy`| `G` for canopy gap or `U` for understorey |
|`Plot`| Plot number (1–40) |
|`Subplot`| Subplot label (`A` or `B`) within the plot |
|`Subplot.no`| Subplot number (1–80) |
|`Genus`| Seedling genus |
|`Species`| Seedling specific epithet |
|`Sp`| Species code formed from the first three letters of the genus and specific epithet, e.g. `Dip.con` |
|`Plant.id`| Seedling identifier, which can include a letter suffix |
|`Diam1`| First stem diameter measurement at the base, 10 cm above ground |
|`Diam2`| Second stem diameter measurement at the base |
|`DBH.1`| First stem diameter measurement at breast height (1.3 m) for seedlings taller than 1.3 m |
|`DBH.2`| Second stem diameter measurement at breast height |
|`Height.apex`| Height to the apical bud |
|`diam`| Mean of the basal diameter measurements |
|`dbh`| Mean of the diameter measurements at breast height |
|`light`| Percentage light in the plot at the start of the experiment |
|`deficit`| Lowest 30-day mean rainfall deficit since the previous census |
|`zero`| Number of rainless days since the previous census |
|`dry`| Length of the longest dry spell since the previous census, in days |
|`excess`| Highest 30-day mean rainfall excess since the previous census |
|`sun`| Mean daily hours of sunshine since the previous census |
|`rain`| Rainfall category since the previous census, based on `deficit`. `Wet` is above −50 mm, `Dry` is between −100 and −50 mm, and `Drought` is below −100 mm. |
|`treat`| Rainfall exclusion treatment for the census interval. `Everwet` means no plastic sheeting and `Drought` means rain was excluded with plastic sheeting. |
|`surv`| Survival status at the census (`1` = alive, `0` = dead) |
|`rgr`| Annual relative growth rate in basal diameter, calculated as the change in log basal diameter divided by elapsed time in years |
|`elev`| Plot elevation (m above sea level) |
|`slp`| Plot slope (degrees) |
|`topo`| Plot topographic class (`Lowland`, `Riparian` or `Ridge`) |

### [Both_tree_functional_traits.xlsx](https://doi.org/10.5281/zenodo.3247631)
Tree functional traits measured during the BALI project in old-growth forest at Danum Valley and Maliau Basin and selectively logged forest at SAFE. The data are on the fourth tab, `Tree_functional_traits`, with column names in row 7. `Summary`, `Taxa` and `Locations` hold workbook metadata and lookups.

[`08_make-figure-07.R`](../code/scripts/08_make-figure-07.R) uses the old-growth records for the study species. It takes wood density from `WD_NB` and calculates specific leaf area in mm²/mg as `LA_cm2_mean * 100 / dry_weight_mg_mean`.

|variable                           |definition                        |
|:----------------------------------|:---------------------------------|
|`location`| Sampling location code listed in the `Locations` tab |
|`forest_type`| `OG` for old-growth forest at Danum Valley or Maliau Basin, or `SL` for selectively logged forest at SAFE |
|`forestplots_name`| Plot name in the ForestPlots database |
|`plot_name_trait_campaign`| Plot name used in the BALI trait campaign |
|`sample_code`| Sample identifier combining plot, tree and branch type |
|`branch_type`| Crown position of the sampled branch (`BS` = sun, `BSH` = shade) |
|`sampling_date`| Date of sampling |
|`tree_id`| Tree tag identifier |
|`species`| Tree species code listed in the `Taxa` tab |
|`height.m`| Tree height (m) |
|`total_K_mg.g`| Leaf potassium per unit dry mass (mg/g) |
|`total_Ca_mg.g`| Leaf calcium per unit dry mass (mg/g) |
|`total_Mg_mg.g`| Leaf magnesium per unit dry mass (mg/g) |
|`total_P_mg.g`| Leaf phosphorus per unit dry mass (mg/g) |
|`N_perc`| Leaf nitrogen concentration (%) |
|`15N_per_mil`| Leaf nitrogen isotope composition (δ¹⁵N, ‰) |
|`C_perc`| Leaf carbon concentration (%) |
|`13C_per_mil`| Leaf carbon isotope composition (δ¹³C, ‰ relative to Vienna Pee Dee Belemnite) |
|`CN`| Leaf carbon-to-nitrogen ratio |
|`DR_mean`| Mean leaf dark respiration per branch (µmol CO₂ m⁻² s⁻¹) |
|`DR_sd`| Standard deviation of leaf dark respiration per branch (µmol CO₂ m⁻² s⁻¹) |
|`DR_n`| Number of leaves per branch used for `DR_mean` |
|`Asat_cons_mean`| Mean light-saturated net photosynthesis per branch after conservative filtering (µmol CO₂ m⁻² s⁻¹) |
|`Asat_cons_sd`| Standard deviation for `Asat_cons_mean` (µmol CO₂ m⁻² s⁻¹) |
|`Asat_cons_n`| Number of leaves per branch used for `Asat_cons_mean` |
|`Amax_cons_mean`| Mean maximum photosynthetic capacity per branch after conservative filtering (µmol CO₂ m⁻² s⁻¹) |
|`Amax_cons_sd`| Standard deviation for `Amax_cons_mean` (µmol CO₂ m⁻² s⁻¹) |
|`Amax_cons_n`| Number of leaves per branch used for `Amax_cons_mean` |
|`Asat_mean`| Mean light-saturated net photosynthesis per branch (µmol CO₂ m⁻² s⁻¹) |
|`Asat_sd`| Standard deviation for `Asat_mean` (µmol CO₂ m⁻² s⁻¹) |
|`Asat_n`| Number of leaves per branch used for `Asat_mean` |
|`Amax_mean`| Mean maximum photosynthetic capacity per branch (µmol CO₂ m⁻² s⁻¹) |
|`Amax_sd`| Standard deviation for `Amax_mean` (µmol CO₂ m⁻² s⁻¹) |
|`Amax_n`| Number of leaves per branch used for `Amax_mean` |
|`LA_cm2_mean`| Mean fresh leaf area (cm²) |
|`LA_cm2_sd`| Standard deviation of fresh leaf area (cm²) |
|`LA_cm2_n`| Number of leaves per branch used for `LA_cm2_mean` |
|`leaf_thickness_mm_mean`| Mean leaf thickness (mm) |
|`fresh_weight_g_mean`| Mean fresh leaf mass (g) |
|`dry_weight_g_mean`| Mean oven-dry leaf mass (g) |
|`dry_weight_mg_mean`| Mean oven-dry leaf mass (mg) |
|`LDMC_mg.g_mean`| Mean leaf dry-matter content, calculated as oven-dry mass divided by water-saturated fresh mass (mg/g) |
|`leaf_thickness_mm_sd`| Standard deviation of leaf thickness (mm) |
|`fresh_weight_g_sd`| Standard deviation of fresh leaf mass (g) |
|`dry_weight_g_sd`| Standard deviation of oven-dry leaf mass (g) |
|`dry_weight_mg_sd`| Standard deviation of oven-dry leaf mass (mg) |
|`LDMC_mg.g_sd`| Standard deviation of leaf dry-matter content (mg/g) |
|`leaf_thickness_mm_n`| Number of leaves per branch used for `leaf_thickness_mm_mean` |
|`fresh_weight_g_n`| Number of leaves per branch used for `fresh_weight_g_mean` |
|`dry_weight_g_n`| Number of leaves per branch used for `dry_weight_g_mean` |
|`dry_weight_mg_n`| Number of leaves per branch used for `dry_weight_mg_mean` |
|`LDMC_mg.g_n`| Number of leaves per branch used for `LDMC_mg.g_mean` |
|`branch_height_m`| Height of the sampled branch (m) |
|`chla_mg.g`| Leaf chlorophyll a per unit dry mass (mg/g) |
|`chlb_mg.g`| Leaf chlorophyll b per unit dry mass (mg/g) |
|`carot_mg.g`| Leaf carotenoids per unit dry mass (mg/g) |
|`Fp_N_mm_mean`| Mean force to puncture the leaf blade divided by the punch circumference (N/mm) |
|`Fp_N_mm_sd`| Standard deviation for `Fp_N_mm_mean` (N/mm) |
|`Fp_N_mm_n`| Number of leaves per branch used for `Fp_N_mm_mean` |
|`specific_Fp_mean`| Mean force to punch per unit leaf thickness (N/mm²) |
|`specific_Fp_sd`| Standard deviation for `specific_Fp_mean` (N/mm²) |
|`specific_Fp_n`| Number of leaves per branch used for `specific_Fp_mean` |
|`WD_B`| Branch wood density measured with bark (g/cm³) |
|`WD_NB`| Branch wood density measured after bark removal (g/cm³) |
|`hemicellulose_perc`| Leaf hemicellulose concentration (%) |
|`cellulose_perc`| Leaf cellulose concentration (%) |
|`lignin_recalcitrants_perc`| Leaf lignin and other recalcitrant compounds (%) |
|`Total_tannin_mg.g`| Total leaf tannins per unit dry mass (mg/g) |
|`Total_phenol_mg.g`| Total leaf phenols per unit dry mass (mg/g) |
|`SLA_mm2.mg_mean`| Mean specific leaf area, calculated as one-sided fresh leaf area divided by oven-dry mass (mm²/mg) |
|`total_K_mg.mm2`| Leaf potassium per unit leaf area (mg/mm²) |
|`total_Ca_mg.mm2`| Leaf calcium per unit leaf area (mg/mm²) |
|`total_Mg_mg.mm2`| Leaf magnesium per unit leaf area (mg/mm²) |
|`total_P_mg.mm2`| Leaf phosphorus per unit leaf area (mg/mm²) |
|`chla_mg.mm2`| Leaf chlorophyll a per unit leaf area (mg/mm²) |
|`chlb_mg.mm2`| Leaf chlorophyll b per unit leaf area (mg/mm²) |
|`carot_mg.mm2`| Leaf carotenoids per unit leaf area (mg/mm²) |
|`tannin_mg.mm2`| Leaf tannins per unit leaf area (mg/mm²) |
|`phenol_mg_mm2`| Leaf phenols per unit leaf area (mg/mm²) |
|`N_mg.mm2`| Leaf nitrogen per unit leaf area (mg/mm²) |
|`C_mg.mm2`| Leaf carbon per unit leaf area (mg/mm²) |
|`hemicellulose_mg.mm2`| Leaf hemicellulose per unit leaf area (mg/mm²) |
|`cellulose_mg.mm2`| Leaf cellulose per unit leaf area (mg/mm²) |
|`lignin_recalcitrants_mg.mm2`| Leaf lignin and other recalcitrant compounds per unit leaf area (mg/mm²) |

## Derived data

### data_cleaned.rds
Seedling-level census records for the 15 species shared by the old-growth canopy gap plots at Danum Valley and six intensively censused plots in the logged Sabah Biodiversity Experiment. [`01_clean-data.R`](../code/scripts/01_clean-data.R) standardises census identifiers, fills missing survey dates, and reconstructs survival histories.

|variable                           |definition                        |
|:----------------------------------|:---------------------------------|
|`plant_id`| Seedling identifier. In old-growth forest it combines block, plant number and canopy class. In logged forest it combines plot, line, planting position and cohort code. |
|`forest_type`| `primary` for old-growth forest at Danum Valley or `logged` for the Sabah Biodiversity Experiment |
|`climber_cut`| Climber-cutting treatment (`1` for logged plots `05`, `11` and `14`, `0` elsewhere) |
|`genus`| Seedling genus |
|`species`| Seedling specific epithet |
|`genus_species`| Genus and specific epithet joined by an underscore |
|`plot`| Two-digit logged forest plot number or Danum Valley block number. Use with `forest_type` to identify plots across sites. |
|`line`| Two-digit planting line within a logged forest plot. Missing for Danum Valley. |
|`position`| Three-digit planting position within a logged forest line. Missing for Danum Valley. |
|`cohort`| `1` for the original plantings at both sites, or `2` for replacement seedlings in the logged forest |
|`plant_no`| Danum Valley planting number, including any letter suffix. Missing for logged forest. |
|`first_survey`| Earliest survey date in the seedling's reconstructed census history |
|`planting_date`| Recorded planting date when available. Missing for Danum Valley. |
|`census_no`| Two-digit chronological census number within each forest type |
|`census_id`| Source census identifier, either a Danum Valley census number or workbook name, or the SBE survey series and sample number joined by an underscore |
|`survey_date`| Recorded survey date, filled when missing using the median date for the plot and census, then the median for that census within the forest type if needed |
|`days`| Time since `first_survey` as an R `difftime` in days |
|`years`| Time since `first_survey` in years, calculated as elapsed weeks divided by 52.25 |
|`days_num`| Numeric version of `days` |
|`survival`| Cleaned census status (`1` = alive, `0` = dead). Missing records in surveyed units are backfilled as dead. For seedlings later found alive after a record of death, earlier records through the last live census are set to alive. |
|`height_apex`| Height to the shoot apex (cm), available for logged forest records where measured |
|`dbh_mean`| Mean of the available stem diameter measurements at breast height (mm) |
|`dbase_mean`| Mean of the available basal stem diameter measurements (mm), estimated from `dbh_mean` with a stem taper model when basal measurements are missing and `dbh_mean` is available |

### data_survival.rds
Survival histories created by [`02_make-survival-data.R`](../code/scripts/02_make-survival-data.R) from `data_cleaned.rds`, with one row per seedling recorded alive at least once. Times are measured from the seedling's first survey.

|variable                           |definition                        |
|:----------------------------------|:---------------------------------|
|`plant_id`| Seedling identifier from `data_cleaned.rds` |
|`time_to_last_alive`| Years from `first_survey` to the last census at which the seedling was recorded alive. Zero is replaced with `0.0000001` for the survival model. |
|`dbh_mean`| Mean stem diameter at breast height (mm) from the last live census |
|`dbase_mean`| Mean or estimated basal stem diameter (mm) from the last live census |
|`genus_species`| Genus and specific epithet joined by an underscore |
|`plot`| Two-digit logged forest plot number or Danum Valley block number |
|`forest_type`| `primary` for old-growth forest at Danum Valley or `logged` for the Sabah Biodiversity Experiment |
|`cohort`| `1` for the original plantings or `2` for logged forest replacements |
|`time_to_dead`| Years from `first_survey` to the first census at which the seedling was recorded dead. `NA` for right-censored seedlings. |
|`censor`| `interval` when death occurred between the last live and first dead census, or `right` when the seedling was still alive at its last census |
|`dbase_mean_sc`| Last-live basal diameter scaled without centring by dividing by `sqrt(sum(x^2) / (n - 1))`, where `x` contains the non-missing `dbase_mean` values and `n` is their count |

### taxonomy.csv
Lookup from the original study names to the accepted names and classification for the 15 study species. The matches were generated in [`2025-09-10_supp-species-names.qmd`](../code/notebooks/2025-09-10_supp-species-names.qmd) using the [World Flora Online Taxonomic Backbone (v.2024.12)](https://doi.org/10.5281/zenodo.14538251).

|variable                           |definition                        |
|:----------------------------------|:---------------------------------|
|`genus_species.ORIG`| Original study name, with a space between genus and specific epithet |
|`Old.ID`| World Flora Online identifier of the matched original name when it differs from the accepted name's identifier |
|`taxonID`| World Flora Online identifier for the accepted name |
|`scientificName`| Accepted scientific name, without the author citation |
|`scientificNameAuthorship`| Botanical author citation for the accepted name |
|`family`| Taxonomic family |
|`subfamily`| Taxonomic subfamily |
|`tribe`| Taxonomic tribe |
|`genus`| Genus of the accepted name |
|`specificEpithet`| Specific epithet of the accepted name |
