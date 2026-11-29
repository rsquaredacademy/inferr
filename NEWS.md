# inferr (development version)

- The README has a new quick example on `wholesale_customers`, with real output.
- Examples, README and vignette use business data: `wholesale_customers` (UCI, CC BY 4.0) and the simulated `campaign_responses`. The old datasets are still exported.

## Bug Fixes

- `ifr_ts_ind_ttest()` now orders groups by factor level (`levels(x)`) rather
  than first-appearance row order, matching `stats::t.test()` and
  `stats::var.test()`.
- P-values are no longer printed as exact zero in the proportion tests, ANOVA,
  t tests, variance tests, chi-square tests or McNemar test. The unrounded
  p-value is retained in the returned object (for example `sig_raw` or
  `pvalue_raw`) and values below the printer's resolution are printed as a
  bound such as `< 0.0001`.
- `ifr_chisq_gof_test()` now rejects any zero expected count, including a
  zero/zero cell, with an error naming the cell and category. Expected values
  are proportions when they sum to one or are all one, and counts otherwise;
  counts must total the sample size. A proportion total is checked on its own
  scale, so `c(.5, .501)` is rejected, and a non-finite or oversized sum is
  rejected before any total comparison. A factor with only one retained
  category is rejected because the test has zero degrees of freedom.
- `ifr_chisq_gof_test()` now removes missing observations and an explicit `NA`
  factor level only, retaining every other declared level, including an
  unused non-NA category, so the hypothesis is not silently changed.
- The touched interfaces now document and enforce their supported domains:
  finite data with absolute value `<= 1e150` where a numeric response is used,
  and sample sizes `<= 1e15`. Inputs outside those limits, and non-finite
  computed moments, stop with an error naming the argument or response. The
  ANOVA sums of squares additionally stop if a positive value underflows at
  the response scale instead of returning zero.
- The two-sample proportion tests error when both sample proportions are zero
  or both are one, naming `p1` and `p2`, because the pooled z test is
  undefined. Other proportions in `[0, 1]` remain supported with positive
  integer sample sizes; z and p remain stored to three decimals.
- `ifr_oneway_anova()` now uses a purely relative constant-response guard
  (`SD <= 1e-12 * mean(abs(x))`), computed from a scaled response so tiny or
  large finite responses do not underflow or overflow. Ordinary results are
  unchanged.
- `ifr_chisq_gof_test()` drops missing observations, including an explicit
  `NA` factor level, with a message before tabulating.
- `ifr_mcnemar_test()` now requires an exact 2 x 2 table of non-negative
  integer counts and rejects an empty table, instead of failing later or
  returning a meaningless result.
- `ifr_os_var_test()` requires at least two non-missing observations and
  `ifr_ts_paired_ttest()` requires at least two complete pairs, with clear
  errors. Correlation significance is reported as `NA` when fewer than three
  pairs remain.
- `ifr_ts_prop_test()` now rejects an empty sample after removing missing
  values, naming `var1` or `var2`.
- `ifr_ts_paired_ttest()` no longer rejects a valid paired t test because an
  ancillary correlation is undefined. With a constant column the correlation
  and its significance print as `NA`, while t, degrees of freedom and the
  p-value are still computed. Two-pair objects print completely instead of
  failing on an `NA` column width.
- `ifr_ts_ind_ttest()` selects the two-sided p-value from the unrounded tails
  and caps it at one, so stored two-sided p-values and `*_raw` fields stay in
  `[0, 1]`. Its Satterthwaite degrees of freedom are calculated from scaled
  variances, so large finite data no longer overflow.
- `ifr_os_var_test()` computes the standard deviation from a scaled sample for
  extremely small data, and its confidence limits from `sigma * sqrt(df / q)`,
  so the chi-square statistic and p-value are scale invariant. The rounded
  chi-square statistic is retained unrounded in `chi_raw` for honest p-value
  bounds.
- `ifr_ts_prop_test()`, `ifr_ts_prop_group()`, `ifr_ts_prop_calc()` and
  `ifr_os_prop_test()` use a factored square root for subnormal probabilities
  and a stable pooled complement near one, so tiny or near-one proportions no
  longer produce an infinite z or a false zero p-value. The unrounded z is
  retained in `z_raw`. A one-sample percentage deviation beyond the largest
  double prints as `> 1e308` or `< -1e308` instead of `Inf`.
- ANOVA and the folded-F row of `ifr_ts_ind_ttest()`, the one-sample variance
  printer and the two-sample variance printer now use their unrounded
  statistics to print an underflowed positive p-value as a bound; they no
  longer display `0.0000` or `0`.
- The newly added raw p-value fields are documented on the help pages for the
  association, Cochran, Levene and two-sample variance tests, together with the
  actual precision and degenerate-case handling of every touched interface.
- `ifr_oneway_anova()` now stops with an error naming the response when the
  response has no variation, instead of returning a `NaN` F statistic and a
  spurious R-squared from floating-point noise.
- `ifr_os_var_test()` now rejects a hypothesised standard deviation that is
  not greater than zero, and `ifr_os_var_test()`, `ifr_ts_ind_ttest()` and
  `ifr_ts_paired_ttest()` now reject a confidence level outside `(0, 1)`.
  `ifr_os_t_test()` uses the same validation for `alpha`.
- `ifr_ts_prop_calc()` now rejects non-positive, non-integer or oversized
  sample sizes and proportions outside `[0, 1]`; `ifr_chisq_gof_test()` and
  `ifr_mcnemar_test()` now reject negative counts.
- `ifr_ts_ind_ttest()` now stores the Satterthwaite degrees of freedom
  unrounded and prints them with two decimals.

# inferr 0.3.3

## Bug Fixes

- `ifr_cochran_qtest()` now maps each factor by its own declared level order,
  accepting factors with different labels and using explicit numeric evidence
  to resolve the shared coding of numeric columns.
- `ifr_cochran_qtest()` now resolves the shared numeric `0/1` or `1/2` coding
  before incomplete rows are dropped, so a homogeneous numeric column of all
  `1`s follows numeric evidence or consistent factor-label hints, and
  ambiguous mixtures error instead of being silently misread.
- `ifr_os_prop_test()` now requires the null probability to be strictly inside
  `(0, 1)`, because the normal approximation is undefined at `prob = 0` or
  `prob = 1`.
- `ifr_runs_test()` now computes its p-value from the upper normal tail, so
  small representable p-values are no longer returned as zero.
- `ifr_os_t_test()` now detects essentially constant data relative to the
  mean, so a change of units no longer changes whether the t statistic can be
  estimated, and numerically degenerate data are rejected.
- `ifr_cochran_qtest()` now keeps the declared levels of a binary factor, so a
  homogeneous factor column is accepted when the pairs are discordant
  elsewhere.
- `ifr_runs_test()` and `ifr_cochran_qtest()` now report a clear error when
  the number of runs has zero variance or the data contain no within-subject
  discordance, instead of returning `NaN`.
- `ifr_mcnemar_test()` now computes both chi-square p-values from the upper
  tail, so small representable p-values are no longer returned as zero.
- `ifr_ts_prop_group()` now defines one success level before tabulating the
  groups, so character, logical and 0/1 outcomes work when a group contains
  only successes or only failures.
- `ifr_binom_calc()`, `ifr_binom_test()`, `ifr_os_prop_test()`,
  `ifr_os_t_test()`, `ifr_runs_test()` and `ifr_cochran_qtest()` now reject
  invalid counts, probabilities, sample sizes and degenerate samples instead
  of returning plausible-looking values. The runs and Cochran tests remove
  incomplete observations with a documented, consistent policy.
- `ifr_cochran_qtest()` now computes its p-value from the upper tail, so small
  representable p-values are no longer returned as zero.
- `ifr_ts_ind_ttest()` now drops unused grouping levels after removing
  incomplete cases, so a factor that declares a third level does not reject
  data with two observed groups.
- `ifr_os_prop_test()` and `ifr_chisq_assoc_test()` now compute p-values from
  unrounded z and chi-square statistics, so the reported decimals match the
  statistical reference.
- `ifr_os_var_test()` now reports the correct confidence interval for the
  standard deviation.
- `ifr_ts_ind_ttest()` now uses t quantiles, rather than normal quantiles, for
  the confidence interval of the mean difference and reports both the pooled
  and Satterthwaite intervals.
- `ifr_cochran_qtest()` now recodes logical, 0/1, 1/2 and two-level factor
  columns to 0/1, and rejects other inputs.
- `ifr_oneway_anova()` now drops incomplete cases and computes the test
  statistics from unrounded sums of squares; the printed table shows the
  p-value instead of `0` and keeps it within the `Sig.` column.
- `ifr_chisq_assoc_test()` no longer returns `NaN` for the likelihood ratio
  statistic when a contingency table contains an empty cell.
- `ifr_chisq_gof_test()` applies Yates correction only when `correct = TRUE`.
- `ifr_os_t_test()` and `ifr_ts_ind_ttest()` now compute p-values and
  confidence intervals from unrounded statistics.
- `ifr_levene_test()` now works with a character grouping variable and reports
  the correct number of observations and denominator degrees of freedom when
  the data contain missing values.
- `ifr_ts_var_test()` now works with a character grouping variable and requires
  exactly two groups.
- `ifr_ts_prop_test()`, `ifr_ts_prop_group()` and `ifr_os_prop_test()` now
  reject variables that are not binary.
- `ifr_ts_paired_ttest()` now drops incomplete pairs instead of failing.
- `ifr_os_t_test()`, `ifr_ts_ind_ttest()` and `ifr_os_var_test()` now drop
  missing values instead of failing.
- `ifr_mcnemar_test()` now requires a 2 x 2 table when variables are supplied.
- `ifr_runs_test()` now reports the number of cases remaining after
  `drop = TRUE`.
- `ifr_chisq_assoc_test()` now returns `NA` for the phi coefficient when the
  table is not 2 x 2.
- The two-sample proportion test output now labels the two-sided p-value as
  `Pr(|Z| > |z|)`.
- Missing suggested packages now produce an informative error message.
- The documentation for `ifr_ts_var_test()` now lists the accepted
  `alternative` values, and the README example runs again.
- `ifr_binom_test()` and `ifr_binom_calc()` now return and print the
  two-sided exact p-value, computed with the same rule as
  `stats::binom.test()`.
- `ifr_binom_test()` now returns an object of class `ifr_binom_test` (which
  also inherits from `ifr_binom_calc`), as documented.
- The binomial test documentation now states that the success is the second
  factor level.
- `ifr_ts_var_test()` now returns the documented two-sided p-value.
- `ifr_ts_prop_group()` and `ifr_ts_prop_calc()` now compute all p-values
  from the unrounded z statistic.
- `ifr_ts_paired_ttest()` now computes p-values and the confidence interval
  of the mean difference from the unrounded t statistic and standard
  deviation.
- `ifr_binom_test()`, `ifr_os_prop_test()`, `ifr_ts_prop_test()`,
  `ifr_ts_prop_group()` and `ifr_chisq_gof_test()` no longer count missing
  categorical values as failures or scale expected counts by missing
  observations.
- `ifr_mcnemar_test()` caps the exact p-value at 1, bounds the continuity
  correction at zero, and defines the no-discordant-pairs case.
- `ifr_chisq_assoc_test()` and `ifr_chisq_gof_test()` bound the continuity
  correction at zero; the goodness-of-fit deviation and standardized residual
  use the signed bounded correction.
- `ifr_ts_paired_ttest()` computes the correlation p-value from the unrounded
  correlation and the upper tail, so it no longer exceeds 1 for negative
  correlations.
- `ifr_levene_test()` no longer interchanges Levene's mean-centred statistic
  with Brown and Forsythe's median-centred statistic.
- `ifr_ts_ind_ttest()` reports the pooled standard deviation using
  `n1 + n2 - 2` in the denominator.
- `ifr_oneway_anova()` handles singleton groups, rejects designs without
  residual degrees of freedom, and uses the upper tail for the p-value so
  representable p-values are not returned as zero.
- `ifr_oneway_anova()` and `ifr_ts_ind_ttest()` work when the data contain
  columns named `x` or `y`.
- `ifr_ts_var_test()` requires exactly two columns, or exactly one outcome
  column with `group_var`, and validates the groups retained after missing
  values are removed.

## Other changes

- The README and pkgdown site were regenerated, so their printed results and
  version match the released package.
- The binomial and runs test documentation now use the correct replacement
  function name, describe `obs_p` as observed, and describe the runs threshold
  correctly.
- `library(inferr)` no longer contacts CRAN or offers to update packages when
  the package is attached.
- The maintainer email is now `aravindhebbali@rsquaredacademy.com`.
- The documented source of the `exam` data now points to a stable page.

# inferr 0.3.2

This is a patch release to fix minor issues.

# inferr 0.3.1

This is a patch release to fix error on R-devel on Debian and Fedora.

# inferr 0.3.0

This is a minor release for bug fixes and API changes. We have completely revamped the API. All the functions now take a `data.frame` or `tibble` as the first argument followed by the variable names. The variable names need not be surrounded by single/double quotes anymore. Please view the guide for more details.

### Bug Fixes

- using if/while statement is used with a condition of length greater than 1 will result in a runtime error and not warning  ([#9](https://github.com/rsquaredacademy/inferr/issues/9))

- error in binomial test ([#11](https://github.com/rsquaredacademy/inferr/issues/11))

The shiny app has been updated to reflect the changes in the API.

# inferr 0.2.0

### New Features

- shiny app for interactive analysis

# inferr 0.1.1

### Bug Fixes

* `binom_test()` accepts non-binary variables (#1).
* `ind_ttest()` should throw an error when the grouping variable has more than 2 levels (#2).
* `ts_prop_test()` should accept only binary variables (#3).
* `var_test()`  should accept only binary variables for the `group_var` input. The number of continuous variables must also not exceed two. (#4).

# inferr 0.1.0

* First release
