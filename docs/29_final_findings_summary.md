# Building Into Risk in Rotterdam

## Final analytical findings

### Study area and sample

- Rotterdam municipality: 92 CBS neighborhoods.
- Residential building inventory: 119,117 BAG buildings.
- Flood scenario: Climate Impact Atlas / LIWO 2026, small probability.
- Raster resolution: 5 by 5 meters.

### Construction cohort results

| Construction period | Buildings | Positive modeled depth | Share |
|---|---:|---:|---:|
| Before 2000 | 101,215 | 9,823 | 9.71% |
| 2000-2014 | 11,150 | 1,332 | 11.95% |
| 2015 onward | 6,752 | 863 | 12.78% |
| Total | 119,117 | 12,018 | 10.09% |

The municipality-wide positive-depth share was approximately 3.1 percentage points higher among buildings constructed from 2015 onward than among buildings constructed before 2000.

These shares use all buildings in each cohort as their denominator. The remaining 107,099 building observations returned NoData, which cannot be assumed to indicate dry conditions.

### Demographic change, 2015-2025

| Indicator | 2015 | 2025 | Change |
|---|---:|---:|---:|
| Population | 623,650 | 672,930 | +7.9% |
| Households | 314,980 | 342,315 | +8.7% |
| Residents aged 65+ | 93,695 | 107,390 | +14.6% |

The share of residents aged 65 and older increased from approximately 15.02% to 15.96%, a change of approximately 0.94 percentage points.

### Within-neighborhood comparison

Of the 52 eligible neighborhoods:

- 13 had a higher positive-depth share among newer buildings.
- 11 had a higher share among older buildings.
- 28 had equal shares.

The mean paired difference was +3.13 percentage points and the median difference was zero. The paired Wilcoxon test returned p = 0.1936.

The municipality-wide pattern was therefore not consistently reproduced within neighborhoods.

### Neighborhood-level associations

| Comparison | Neighborhoods | Pearson r | Pearson p | Spearman rho | Spearman p |
|---|---:|---:|---:|---:|---:|
| Newer construction share and positive-depth share | 86 | -0.0617 | 0.5724 | 0.1471 | 0.1766 |
| Change in 65+ population share and positive-depth share | 85 | -0.0564 | 0.6080 | 0.1827 | 0.0943 |

Neither comparison showed a statistically significant association at the conventional 5% level. These tests are exploratory and do not explicitly account for spatial dependence.

The aging statistics originate from Script 25 and were carried forward into the final validation summary.

### Raster and computational validation

- Total raster cells: 36,036,704.
- NoData cells: 32,041,897.
- Positive cells: 3,645,218.
- Recorded-zero cells: 349,589.
- Building extraction mismatches: 0.
- Final computational validation checks passed: 30.

### Conclusion

Recently constructed residential buildings in Rotterdam have a higher observed municipality-wide share of positive modeled flood-depth values than older residential buildings. However, the difference is not consistently reproduced within neighborhoods.

Neighborhood-level associations with newer construction and population aging are weak. The analysis does not establish that recent construction or demographic change causes greater flood exposure.

The findings describe positive modeled flood-depth observations under one selected scenario. They should not be interpreted as building-specific flood probabilities, confirmed flood-free conditions or estimates of comprehensive flood risk.

For methodological details and limitations, see `methodology.md` and `limitations_register.csv`.
