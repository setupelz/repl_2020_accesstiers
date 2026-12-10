# Replication notes

Pelz, S. and Urpelainen, J. (2020). Measuring and explaining household access to electrical energy services: Evidence from rural northern India. *Energy Policy*. https://doi.org/10.1016/j.enpol.2020.111782

The repository has been audited and updated since publication. The following minor changes were identified.

The archive was rerun against the published article and its journal supplement. Fixed text and tables (Tables 1, 2, 3 and 5) were not regenerated and were not checked.

## Changes to results

**1. Section 1: the statement that reliability "showed no statistically significant association" with supply satisfaction holds for the OLS models of service counts (Table 6), not for the satisfaction models.**

In the logit models of satisfaction (Fig. 4 table), monthly outage days (−0.009, p = 0.009) and the reliability tier (0.043, p < 0.001) are both significant. The Conclusion does not repeat the statement.

## Text and labels

**2. Supplementary Table A2(a):** six of eight row labels sit against another variable's value. The coefficients are as estimated, but the table code matched names to values by pattern: `stargazer(order = ...)` matches names as patterns, so "reliability" matched two variables, and the control labels were listed in reverse order.

| Label as published | Value shown | Variable the value belongs to |
| --- | --- | --- |
| Availability Tier | 0.219 | Reliability tier |
| Reliability Tier | 0.924 | Availability tier |
| Time to City | 0.014 / 0.009 | Household size |
| Village Community Spaces | −0.367 / −0.319 | Log monthly expenditure |
| Household Size | 0.006 | Village community spaces |
| Log Monthly Expenditure | −0.002 | Time to city |

With each label against its own value, the availability tier has the larger association with supply satisfaction (0.924 against 0.219), as the average marginal effects beside it and the main text state. Log monthly expenditure has a negative, significant association with satisfaction, which the published labels do not show.

**3. Section 4.1:** the text gives the 2018 supply-access index for Uttar Pradesh as 45%. Fig. 2(c) prints 42%.

**4. Section 4.1:** the mean of 3.2 services is unweighted. Every other descriptive figure in the paper is survey-weighted; the weighted mean is 3.27.

**5. Supplementary Table A3(a):** the row labelled "Log Monthly Expenditures (2 std)" is monthly expenditure in levels, rescaled by two standard deviations. The Fig. 5 table label matches the variable.

**6. Supplementary Table A2 caption:** it says numeric variables are scaled and centred. The satisfaction models use unscaled variables.

**7. Supplementary Table A1:** the column header reads "Wave 2014". The survey wave is 2015.

## Notes on method

The right panel of Fig. 3 uses different denominators across its bins. The "0 hours" bin counts households without electricity, while the other bins leave them out. Columns for a state and wave therefore sum to more than 100% (Bihar 2015 sums to 133%, Bihar 2018 to 110%). The caption reads the bins as shares of households. The figure reproduces as published.

## Changes made to run the archive

These restore the published code or fix the software environment. No analysis logic was changed.

- `Code/load_analysis_data.R` follows the version deposited on Harvard Dataverse (doi:10.7910/DVN/JXP0YF), with a header and paths to `Data/raw/` added. The local copy had been edited in September 2021, after publication, and no longer loaded the data. It is kept as `Code/checks/load_data_edited_after_publication.R.txt`.
- Travel time to the nearest city is read from `Data/raw/timetocity.csv`, which holds the village code and travel time only; `Code/checks/rebuild_timetocity.R` recomputes it from the public Weiss et al. (2018) travel-time raster and matches all 756 values.
- Package versions are pinned in `renv.lock` to July 2020. fixest 0.6.0 needs a build flag on R 4.2 or later (see `renv/build/`).
