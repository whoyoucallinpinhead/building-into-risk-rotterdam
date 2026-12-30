# Building Into Risk in Rotterdam

### Residential construction, demographic change and modeled flood exposure

**Jack Agron | December 2026**

An independent spatial research project examining how residential construction and demographic change intersect with modeled flood hazards in Rotterdam, the Netherlands.

![Building Into Risk in Rotterdam](outputs/maps/MAP-06_building_into_risk_rotterdam.png)

[Download the full-resolution publication map (PDF)](outputs/maps/MAP-06_building_into_risk_rotterdam.pdf)

## Research question

To what extent are recently constructed residential buildings in Rotterdam exposed to modeled flooding compared with older residential buildings, and how does this exposure intersect with neighborhood-level demographic change and population aging?

## Key findings

The analysis covers 119,117 residential buildings across Rotterdam municipality. Buildings constructed from 2015 onward had a positive modeled flood-depth share of 12.8%, compared with 9.7% among buildings constructed before 2000.

| Construction period | Residential buildings | Positive-depth share |
|---|---:|---:|
| Before 2000 | 101,215 | 9.7% |
| 2000-2014 | 11,150 | 11.9% |
| 2015 onward | 6,752 | 12.8% |

The municipality-wide difference of approximately 3.1 percentage points was not consistently reproduced within individual neighborhoods. Among 52 eligible neighborhoods, 13 had a higher share for newer buildings, 11 had a higher share for older buildings and 28 had equal shares.

Between 2015 and 2025, Rotterdam's population grew by 7.9%, the number of households grew by 8.7% and the population aged 65 and older grew by 14.6%.

Neighborhood-level associations between positive modeled depth, newer construction and population aging were weak and statistically insignificant at the conventional 5% level.

## Construction and modeled flood exposure

![Flood-depth observations by construction cohort](outputs/figures/FIG-02_flood_exposure_by_cohort.png)

## Demographic change

![Population aging in Rotterdam](outputs/maps/MAP-02_rotterdam_population_aging.png)

## Spatial relationships

![Flood-depth observations and newer construction](outputs/maps/MAP-05_flood_coverage_new_construction.png)

## Data and methods

The project combines Dutch BAG building records, CBS neighborhood-level demographic statistics and the Climate Impact Atlas / LIWO 2026 small-probability flood-depth scenario.

The workflow includes spatial data acquisition, residential building classification, historical demographic analysis, raster extraction, neighborhood aggregation, statistical comparison and cartographic presentation.

All spatial analysis uses EPSG:28992. Flood-depth observations are extracted from a 5 by 5 meter raster at representative building point locations.

### Software

- R and RStudio
- QGIS 3.44
- Spatial vector and raster processing
- Descriptive statistics and correlation analysis

## Important limitations

The analysis measures the share of residential buildings with positive modeled flood-depth observations under one selected scenario.

Of the 119,117 residential buildings, 12,018 returned positive modeled depths and 107,099 returned NoData. NoData is not interpreted as confirmed absence of flooding.

The study does not estimate annual building-specific flood probabilities, flood damages or comprehensive flood risk. Buildings are counted individually rather than weighted by their number of dwellings or occupants.

Neighborhood-level associations are descriptive and do not establish causal relationships or individual-level exposure.

## Repository structure

```text
scripts/          R acquisition, analysis and validation scripts
docs/             Methodology, sources, limitations and findings
outputs/
  maps/           Analytical maps and final QGIS publication map
  figures/        Statistical visualizations
  tables/         Analytical results and validation tables
```

## Documentation

- [Full methodology](docs/methodology.md)
- [Final analytical findings](docs/29_final_findings_summary.md)
- [Data source register](docs/data_source_register.csv)
- [Limitations register](docs/limitations_register.csv)
- [Flood raster validation report](docs/28_flood_raster_validation_report.txt)

## Reproducibility

The numbered R scripts document the acquisition, processing, analytical and validation workflow. Intermediate diagnostic scripts are retained to make the research process transparent.

Large source datasets and generated spatial intermediates are excluded from the repository. Source references are provided in the data source register. Reproduction requires obtaining the corresponding data and restoring the local project directory structure.

The original flood raster is available through the Climate Impact Atlas data download service:

`maximale_waterdiepte_nederland_kleine_kans_20260128.tif`

The repository documents the research workflow but is not a self-contained, one-click reproduction package.

## Data attribution

- BAG: Kadaster / PDOK.
- Neighborhood boundaries and demographic statistics: CBS.
- Flood-depth data: Climate Impact Atlas, 2026 (CC BY 4.0), based on LIWO.
- Waterways and geographic context: OpenStreetMap contributors ([copyright and attribution](https://www.openstreetmap.org/copyright)).

Analysis, interpretation and cartography by Jack Agron.
