# Methodology

## 1. Research objective

This study examines the spatial relationship between residential construction, modeled flood exposure and demographic change in Rotterdam. It compares residential buildings of different construction periods and investigates whether neighborhood-level patterns of newer construction and population aging correspond with positive modeled flood-depth observations.

The analysis is descriptive and exploratory. It does not estimate causal effects, expected flood damages or comprehensive flood risk.

## 2. Study area and spatial framework

The study area is Rotterdam municipality (CBS municipality code GM0599). The geographic framework consists of 92 neighborhoods from the CBS Wijk- en Buurtkaart 2025, version 2.

Spatial processing uses the Dutch national projected coordinate reference system, Amersfoort / RD New (EPSG:28992).

## 3. Data sources

The analysis combines three principal sources:

- BAG building and residential-use information obtained through PDOK.
- CBS neighborhood boundaries and historical demographic statistics.
- Climate Impact Atlas / LIWO 2026 maximum modeled flood depth for the small-probability scenario (kleine kans).

OpenStreetMap-derived waterways and geographic context support the cartographic presentation. They are not used to calculate the statistical results.

The data source register provides source references and their analytical roles.

## 4. Residential building inventory

The BAG acquisition and recovery workflow produced an inventory of 244,780 building records. Residential-use and building-status checks were subsequently applied to establish the analytical residential inventory.

The final sample consists of 119,117 currently in-use buildings with registered residential use. Mixed-use buildings with a residential function are included.

The analytical unit is an individual BAG building (pand), not a dwelling, household or resident. Apartment buildings and detached houses therefore each count as one building.

Buildings are divided into three construction cohorts:

| Construction period | Buildings |
|---|---:|
| Before 2000 | 101,215 |
| 2000-2014 | 11,150 |
| 2015 onward | 6,752 |
| Total | 119,117 |

BAG construction year represents the registered construction year of the building. It does not necessarily represent the year of first occupancy, conversion to residential use or subsequent renovation.

The inventory represents the current building stock. Buildings demolished before the acquisition date are not reconstructed.

## 5. Demographic change

Historical CBS demographic observations cover 2015 through 2025 using the harmonized 2025 neighborhood framework supplied by CBS.

The principal demographic indicators are total population, total households, population aged 65 and older, and the share of residents aged 65 and older.

Population and household growth are calculated as percentage changes relative to their respective 2015 values.

Population aging is measured as the percentage-point difference between the share of residents aged 65 and older in 2025 and the corresponding share in 2015.

Missing or unsuitable observations are excluded from the relevant comparison rather than imputed. Percentage changes require a valid nonzero baseline.

The number of eligible neighborhoods consequently differs between indicators. The aging and flood-depth comparison includes 85 neighborhoods.

## 6. Flood hazard data

The flood dataset is the Climate Impact Atlas / LIWO 2026 maximum modeled flood-depth composite for the small-probability scenario.

Original raster filename:

`maximale_waterdiepte_nederland_kleine_kans_20260128.tif`

The national raster was cropped to the Rotterdam study extent. The resulting raster retains its original 5 by 5 meter cell resolution and EPSG:28992 coordinate system.

Flood depths are expressed in meters according to the source map documentation. The GeoTIFF itself does not explicitly declare a measurement unit.

The dataset represents modeled maximum flood depths under the selected scenario. It does not provide a building-specific annual probability of flooding.

The analysis does not reconstruct historical flood conditions or compare multiple flood-probability scenarios.

## 7. Building-level flood-depth extraction

A representative point was generated for each residential building. Raster values were extracted at these point locations.

Each building observation was classified as:

- Positive modeled depth: a finite raster value greater than zero.
- Recorded zero depth: a finite raster value equal to zero.
- NoData: no numeric raster observation at the sampled location.

Of the 119,117 residential buildings, 12,018 returned positive modeled depth values, 107,099 returned NoData and none returned recorded zero depth.

NoData semantics could not be conclusively established from the available raster metadata. NoData is therefore retained as a separate classification and is not interpreted as confirmed dry conditions or absence of flood hazard.

The principal indicator is calculated as:

Positive-depth share (%) = 100 x number of buildings with positive modeled depth / total number of buildings in the relevant group.

The denominator includes buildings with NoData. The indicator measures the observed share of the inventory with positive modeled depth values, not the proportion of buildings confirmed to be flood-prone.

Sampling at one point per building does not capture the full spatial variation of flood depth across individual building footprints.

## 8. Construction cohort comparisons

Municipality-wide positive-depth shares are calculated separately for the three construction cohorts.

The main comparison contrasts buildings constructed from 2015 onward with buildings constructed before 2000.

A within-neighborhood comparison was also conducted to examine whether the municipality-wide pattern persists at a finer spatial scale.

Neighborhoods were eligible when they contained at least 10 residential buildings from each of the two comparison cohorts. This produced 52 eligible neighborhoods.

For each eligible neighborhood, the positive-depth share of newer buildings was compared with the corresponding share of older buildings.

The paired differences were summarized using their mean, median and direction. A paired Wilcoxon signed-rank test was used as an exploratory statistical comparison.

The minimum building-count threshold reduces instability associated with very small cohorts but does not eliminate sampling or spatial dependence concerns.

## 9. Neighborhood-level associations

Residential building points were spatially assigned to CBS neighborhoods. Of the 119,117 building observations, 119,112 were assigned successfully and five remained unmatched.

The unmatched observations remain in the municipality-wide cohort totals but are excluded from neighborhood-level aggregation.

Neighborhood positive-depth shares were compared with:

- The share of residential buildings constructed from 2015 onward.
- The change in the population share aged 65 and older between 2015 and 2025.

Pearson and Spearman correlation coefficients were calculated using neighborhoods with valid paired observations.

These correlations are descriptive, unadjusted neighborhood-level associations. They do not establish causal relationships or individual-level demographic exposure.

Conventional statistical significance is assessed at the 5% level. Reported p-values should be interpreted cautiously because spatial dependence is not explicitly modeled.

## 10. Cartographic presentation

R was used to generate analytical maps, statistical figures and supporting tables. QGIS was used to prepare the final publication layout.

The final QGIS map focuses on a selected stretch of the central Rotterdam waterfront. Its statistical sidebar summarizes municipality-wide results, rather than results restricted to the displayed map extent.

The municipal inset identifies the location of the detailed waterfront map.

The displayed flood-depth color scale is capped at 5 meters for readability. Values at or above this threshold share the upper display color. The analytical raster values are not capped.

The gray remainder of each construction cohort bar represents the proportion without a positive modeled depth observation. It does not represent confirmed absence of flooding.

## 11. Validation and reproducibility

The R workflow includes source verification, geographic and demographic audits, building inventory checks, raster validation and final computational consistency checks.

Independent re-extraction of flood-depth values reproduced all 119,117 saved building observations without numerical mismatches.

The final validation script reported 30 successful computational checks. These checks establish internal consistency but do not independently validate the physical accuracy of the underlying flood model.

Scripts are numbered according to the project workflow. Intermediate diagnostic scripts are retained to document acquisition decisions and validation procedures.

Large source datasets and generated spatial intermediates are maintained locally rather than included in the public repository.

The original raster validation report is preserved as an audit record. Its unresolved unit declaration refers specifically to the GeoTIFF metadata.

## 12. Scope of interpretation

This study measures the spatial coincidence of current residential buildings and positive modeled flood depths under one selected scenario.

It does not estimate flood damage, individual vulnerability, household exposure, future construction decisions or comprehensive flood risk.

The results identify patterns relevant to urban development and environmental planning, while recognizing the limitations of building-level point sampling, neighborhood aggregation and unresolved NoData semantics.

See `limitations_register.csv` for the complete limitations register.
