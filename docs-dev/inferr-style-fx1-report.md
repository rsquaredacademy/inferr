# inferr-style-fx1 writing-style report

The audit's 73 proposals are applied to `vignettes/intro.Rmd` and `README.Rmd`; `README.md` is regenerated.

All example code, arguments, data and comments are unchanged apart from chunk boundaries and blank lines. Package code and tests are unchanged.

This is the implementation hand-off for Claude review; no Claude review is claimed here.

## Inputs and method

- Read `F:/pm/notes/2026-11-22-inferr-style/report.md`, including its introduction and spelling evidence, and all entries in `proposals.json`.
- Started on `task/inferr-style` at develop `1e3fb1e`, which contains the t-test sign correction in inferr#109. No branch change, push or remote repository operation was performed.
- Installed an archive of this revision into `.fx1-tmp/lib` before the first vignette knit. The initial HTML and Markdown are `.fx1-tmp/baseline/intro.html` and `.fx1-tmp/baseline/intro.md`.
- Applied proposals in descending original line order within each file. There were 72 matching old-text checks (including insertions) and one expected mismatch, proposal 12. No proposal was skipped.
- The audit's spelling searches in olsrr and descriptr found no evidence for either convention. British spelling is used as requested.
- Some printers omit the descriptive counts needed for business readings. A separate scratch-only R Markdown document, `.fx1-tmp/supplement.Rmd`, was knitted against the same temporary installation. Its printed output is `.fx1-tmp/supplement.md`; the relevant output and all summary expressions are preserved below. The example calls in the two requested source files were not augmented.
- All heavy commands ran through `bash ~/.claude/bin/heavy-slot.sh pkg-inferr-style-fx1 <command>`. The wrapper recognised this queue job's already-counted slot.

## Proposal disposition

Applied as is: 47. Applied with changes: 26. Skipped: 0. IDs follow JSON order; line numbers refer to the audit input. Moving a purpose before its call is recorded as a change even when its wording is retained.

| ID | File | Original lines | Status | Detail |
|---:|---|---|---|---|
| 1 | `vignettes/intro.Rmd` | 15-18 | Applied as is | Exact proposed wording retained; result numbers independently verified where present. |
| 2 | `vignettes/intro.Rmd` | 26 | Applied with changes | Put the test-list introduction and the explanation of assumptions in separate paragraphs. |
| 3 | `vignettes/intro.Rmd` | 44-47 | Applied as is | Exact proposed wording retained; result numbers independently verified where present. |
| 4 | `vignettes/intro.Rmd` | 62 | Applied as is | Exact proposed wording retained; result numbers independently verified where present. |
| 5 | `vignettes/intro.Rmd` | 66 | Applied with changes | Put the scale explanation before the purpose so the question immediately precedes the call. |
| 6 | `vignettes/intro.Rmd` | 72 | Applied with changes | Move the geometric-mean definition to its own paragraph; keep the verified estimate and target in the reading. |
| 7 | `vignettes/intro.Rmd` | 76 | Applied as is | Exact proposed wording retained; result numbers independently verified where present. |
| 8 | `vignettes/intro.Rmd` | 80 | Applied with changes | Use a lower-tail purpose for the first unchanged call and a separate purpose for the all-alternatives call. |
| 9 | `vignettes/intro.Rmd` | 90 | Applied with changes | Replace the prompt with exp(0.3201217), rounded to 1.38; add a separate reading for the lower-tail call. |
| 10 | `vignettes/intro.Rmd` | 94-98 | Applied as is | Exact proposed wording retained; result numbers independently verified where present. |
| 11 | `vignettes/intro.Rmd` | 102 | Applied with changes | Put the scale explanation before the purpose so the question immediately precedes the call. |
| 12 | `vignettes/intro.Rmd` | 108 | Applied with changes | Old text differs because develop already corrects the sign; use exp(-(-1.575)), about 4.8 times retail versus the other channel, and cover both mean tests. |
| 13 | `vignettes/intro.Rmd` | 112 | Applied as is | Exact proposed wording retained; result numbers independently verified where present. |
| 14 | `vignettes/intro.Rmd` | 123 | Applied as is | Exact proposed wording retained; result numbers independently verified where present. |
| 15 | `vignettes/intro.Rmd` | 125 | Applied as is | Exact proposed wording retained; result numbers independently verified where present. |
| 16 | `vignettes/intro.Rmd` | before 132 | Applied as is | Exact proposed wording retained; result numbers independently verified where present. |
| 17 | `vignettes/intro.Rmd` | 135 | Applied as is | Exact proposed wording retained; result numbers independently verified where present. |
| 18 | `vignettes/intro.Rmd` | 148 | Applied as is | Exact proposed wording retained; result numbers independently verified where present. |
| 19 | `vignettes/intro.Rmd` | 152 | Applied with changes | Separate sample preparation from the test and give each its own purpose. |
| 20 | `vignettes/intro.Rmd` | before 159 | Applied as is | Exact proposed wording retained; result numbers independently verified where present. |
| 21 | `vignettes/intro.Rmd` | 162 | Applied as is | Exact proposed wording retained; result numbers independently verified where present. |
| 22 | `vignettes/intro.Rmd` | before 174 | Applied as is | Exact proposed wording retained; result numbers independently verified where present. |
| 23 | `vignettes/intro.Rmd` | 177-181 | Applied as is | Exact proposed wording retained; result numbers independently verified where present. |
| 24 | `vignettes/intro.Rmd` | 185 | Applied with changes | Use a lower-tail purpose for the first unchanged call; add a separate purpose for all alternatives. |
| 25 | `vignettes/intro.Rmd` | 195 | Applied with changes | Replace the prompt with observed standard deviation 1.1162, rounded to 1.12; give the lower-tail call its own reading. |
| 26 | `vignettes/intro.Rmd` | 199 | Applied as is | Exact proposed wording retained; result numbers independently verified where present. |
| 27 | `vignettes/intro.Rmd` | 205 | Applied with changes | Put the scale explanation before the purpose so the question immediately precedes the call. |
| 28 | `vignettes/intro.Rmd` | 212 | Applied as is | Exact proposed wording retained; result numbers independently verified where present. |
| 29 | `vignettes/intro.Rmd` | 216 | Applied as is | Exact proposed wording retained; result numbers independently verified where present. |
| 30 | `vignettes/intro.Rmd` | 227 | Applied as is | Exact proposed wording retained; result numbers independently verified where present. |
| 31 | `vignettes/intro.Rmd` | before 231 | Applied as is | Exact proposed wording retained; result numbers independently verified where present. |
| 32 | `vignettes/intro.Rmd` | before 236 | Applied as is | Exact proposed wording retained; result numbers independently verified where present. |
| 33 | `vignettes/intro.Rmd` | 239 | Applied as is | Exact proposed wording retained; result numbers independently verified where present. |
| 34 | `vignettes/intro.Rmd` | 243 | Applied with changes | Put the scale explanation before the purpose so the question immediately precedes the call. |
| 35 | `vignettes/intro.Rmd` | 249 | Applied with changes | Replace the prompt with exponentiated printed regional means, with rounding stated below. |
| 36 | `vignettes/intro.Rmd` | 252-253 | Applied as is | Exact proposed wording retained; result numbers independently verified where present. |
| 37 | `vignettes/intro.Rmd` | 264 | Applied as is | Exact proposed wording retained; result numbers independently verified where present. |
| 38 | `vignettes/intro.Rmd` | before 268 | Applied as is | Exact proposed wording retained; result numbers independently verified where present. |
| 39 | `vignettes/intro.Rmd` | before 272 | Applied as is | Exact proposed wording retained; result numbers independently verified where present. |
| 40 | `vignettes/intro.Rmd` | 275 | Applied as is | Exact proposed wording retained; result numbers independently verified where present. |
| 41 | `vignettes/intro.Rmd` | 286 | Applied with changes | Replace the prompt with retail shares from the supplementary knitted region-by-channel counts. |
| 42 | `vignettes/intro.Rmd` | 295 | Applied with changes | Replace the prompt with above-median shares from the supplementary knitted channel-by-spending counts. |
| 43 | `vignettes/intro.Rmd` | 299 | Applied as is | Exact proposed wording retained; result numbers independently verified where present. |
| 44 | `vignettes/intro.Rmd` | 305 | Applied with changes | Put the scale explanation before the purpose so the question immediately precedes the call. |
| 45 | `vignettes/intro.Rmd` | 312 | Applied as is | Exact proposed wording retained; result numbers independently verified where present. |
| 46 | `vignettes/intro.Rmd` | 322 | Applied with changes | Replace the prompt with the printed standard deviations for all regions, in descending order. |
| 47 | `vignettes/intro.Rmd` | 325 | Applied as is | Exact proposed wording retained; result numbers independently verified where present. |
| 48 | `vignettes/intro.Rmd` | 329 | Applied with changes | Put the matched-customer explanation before the purpose so the question immediately precedes the call. |
| 49 | `vignettes/intro.Rmd` | 335 | Applied as is | Exact proposed wording retained; result numbers independently verified where present. |
| 50 | `vignettes/intro.Rmd` | 339-346 | Applied as is | Exact proposed wording retained; result numbers independently verified where present. |
| 51 | `vignettes/intro.Rmd` | 356 | Applied as is | Exact proposed wording retained; result numbers independently verified where present. |
| 52 | `vignettes/intro.Rmd` | 358 | Applied as is | Exact proposed wording retained; result numbers independently verified where present. |
| 53 | `vignettes/intro.Rmd` | before 363 | Applied as is | Exact proposed wording retained; result numbers independently verified where present. |
| 54 | `vignettes/intro.Rmd` | 364 | Applied as is | Exact proposed wording retained; result numbers independently verified where present. |
| 55 | `vignettes/intro.Rmd` | before 369 | Applied as is | Exact proposed wording retained; result numbers independently verified where present. |
| 56 | `vignettes/intro.Rmd` | 372 | Applied with changes | Use neutral wording about fewer or more runs than expected; retain the threshold explanation. |
| 57 | `vignettes/intro.Rmd` | 395 | Applied with changes | Replace the prompt with five separate readings using each call's printed runs, expectation and threshold. |
| 58 | `README.Rmd` | 26 | Applied as is | Exact proposed wording retained; result numbers independently verified where present. |
| 59 | `README.Rmd` | 62-63 | Applied as is | Exact proposed wording retained; result numbers independently verified where present. |
| 60 | `README.Rmd` | before 75 | Applied with changes | Put the scale explanation before the purpose so the question immediately precedes the call. |
| 61 | `README.Rmd` | before 80 | Applied with changes | Move the geometric-mean definition to its own paragraph; keep the verified estimate and target in the reading. |
| 62 | `README.Rmd` | before 83 | Applied with changes | Put the scale explanation before the purpose so the question immediately precedes the call. |
| 63 | `README.Rmd` | before 87 | Applied with changes | Replace the prompt with exponentiated printed regional means, with rounding stated below. |
| 64 | `README.Rmd` | before 90 | Applied as is | Exact proposed wording retained; result numbers independently verified where present. |
| 65 | `README.Rmd` | before 94 | Applied with changes | Replace the prompt with retail shares from the supplementary knitted region-by-channel counts. |
| 66 | `README.Rmd` | before 97 | Applied with changes | Put the scale explanation before the purpose so the question immediately precedes the call. |
| 67 | `README.Rmd` | before 101 | Applied as is | Exact proposed wording retained; result numbers independently verified where present. |
| 68 | `README.Rmd` | before 104 | Applied as is | Exact proposed wording retained; result numbers independently verified where present. |
| 69 | `README.Rmd` | before 108 | Applied as is | Exact proposed wording retained; result numbers independently verified where present. |
| 70 | `README.Rmd` | before 111 | Applied as is | Exact proposed wording retained; result numbers independently verified where present. |
| 71 | `README.Rmd` | before 115 | Applied as is | Exact proposed wording retained; result numbers independently verified where present. |
| 72 | `README.Rmd` | 118-120 | Applied as is | Exact proposed wording retained; result numbers independently verified where present. |
| 73 | `README.Rmd` | 124 | Applied as is | Exact proposed wording retained; result numbers independently verified where present. |

## Sign correction

Proposal 12 is the only old-text mismatch. The audit expects “positive mean difference”; the checked-out prose already says “negative mean difference (hotel/restaurant/cafe minus retail)”. The baseline output prints means 7.933 and 9.508, difference -1.575, and the null hypothesis explicitly subtracts retail from hotel/restaurant/cafe. The new reading reverses this comparison for a business-facing ratio: `exp(-(-1.575)) = 4.8307416`, reported as about 4.8 times for retail. It does not reuse the proposal's 13,469 and 2,787 estimates, which are not the direct rounded exponentials of these printed means.

The paired output still prints grocery minus milk as positive 0.3201217. Proposal 9's direction is therefore retained after verification. None of the other proposed readings requires reversal because of the sign correction. The separate paired lower-tail reading states that its directional alternative is unsupported; it does not claim significance from the all-alternatives call.

## Numbers in the finished readings

Every numeric value in a reading is listed below. Repeated readings share a row with all applicable chunk labels. Percentages are observed shares, not percentage changes. Exponentials use the displayed log means or differences, with no precision inferred from unprinted values.

`V` means the final knitted vignette `.fx1-tmp/final/intro.md`; `R` means generated `README.md`; `S` means supplementary knitted output `.fx1-tmp/supplement.md`. The final vignette repeats the baseline test outputs after splitting. The supplementary output is included below so it remains reviewable after scratch files are removed.

| Reading locations | Every value used | Printed source and calculation | Inference source |
|---|---|---|---|
| V `ttest`; R `infer1` | 4,634; 4,000 | Mean 8.4412: `exp(8.4412) = 4634.1126`, rounded to 4,634; null log mean 8.29404964010203: exponential rounds to 4,000, also the unchanged call's target. | Two-sided p = 0.00594; upper-tail p = 0.00297 in V. |
| V `pair1`, `pair_all` | 1.38 | Mean grocery-minus-milk difference 0.3201217: `exp(0.3201217) = 1.3772954`, rounded to 1.38. | Lower-tail p = 1.000 in `pair1`; two-sided and upper-tail p < 0.001 in `pair_all`. |
| V `ind` | 4.8 | Difference -1.575 is hotel/restaurant/cafe minus retail; `exp(1.575) = 4.8307416`, rounded to 4.8. | Pooled and Satterthwaite two-sided p < 0.0001; their lower-tail p < 0.0001, upper-tail p = 1.0000. |
| V `os_prop1`, `os_prop2` | 67%; 50% | Observed proportion 0.67 and expected proportion 0.5; multiply by 100. | Two-sided p < 0.0001. |
| V `ts_prop2`, `ts_prop1`, `ts_prop3` | 68.8%; 65.8% | S email counts: new 55/(25+55) = 0.6875; returning 79/(41+79) = 0.6583333; multiply by 100 and round to one decimal. | Each unchanged test prints z = 0.43, two-sided p = 0.667. |
| V `os_var`, `os_var_all` | 1.12; 1 | Printed standard deviation 1.1162, rounded to 1.12; printed null standard deviation 1. | Lower-tail p = 0.9997; all-alternatives two-sided p = 0.0007 and upper-tail p = 0.0003. |
| V `ts_var1`, `lev1`; R `lev1` | 0.93; 0.60 | Printed channel standard deviations: hotel/restaurant/cafe 0.93 and retail 0.6. | Variance-ratio upper-tail p < 0.0001; all three Levene/Brown-Forsythe versions have p between 0.0005 and 0.0006. |
| V `binom_calc`, `binom_calc2` | 60%; 50% | Printed observed returning-customer proportion 0.6 and expected proportion 0.500; multiply by 100. | Two-sided p = 0.005685. |
| V `anova`; R `anova` | 6,021; 4,551; 4,264 | Printed regional means: Porto 8.703, other 8.423, Lisbon 8.358; exponentials 6020.9480, 4550.5346, 4264.1579, rounded to whole spending units. | ANOVA p = 0.2122285. |
| V `gof1`, `gof2` | 32.3%; 67.7% | Printed retail count 142 and other-channel count 298; total 440; `100*142/440 = 32.2727...`, `100*298/440 = 67.7272...`; round to one decimal. | Both uncorrected and continuity-corrected p < 0.0001. |
| V `chi1`; R `chi1` | 40.4%; 33.2%; 23.4% | S region-by-channel counts: Porto retail 19/(28+19), other 105/(211+105), Lisbon 18/(59+18); multiply by 100 and round to one decimal. | Pearson p = 0.1137 and likelihood-ratio p = 0.1075. |
| V `chi2` | 97.2%; 27.5% | S channel-by-above-median counts: retail 138/(4+138), hotel/restaurant/cafe 82/(216+82); multiply by 100 and round to one decimal. | Pearson, likelihood-ratio, continuity-adjusted and Mantel-Haenszel p < 0.0001. |
| V `lev2` | 1.15; 1.07; 0.90 | Printed standard deviations: other 1.15, Lisbon 1.07, Porto 0.9; trailing zero is formatting. | Median, mean and trimmed-mean versions print p = 0.3541, 0.3493 and 0.3559. |
| V `cochran`; R `cochran` | 38%; 41% | S campaign rates 0.380, 0.385, 0.410, from counts 76, 77 and 82 of 200; minimum and maximum times 100. | Cochran's Q p = 0.7948. |
| V `mc3`, `mc1`, `mc2`; R `mc1` | 28%; 53% | Printed paired table: bought-before row total 56 of 200, bought-after column total 106 of 200; `100*56/200 = 28`, `100*106/200 = 53`. The binary order is established by the unchanged arguments. | McNemar asymptotic and exact p < 0.0001. |
| V `runs1` | 21; 72; 100.75 | Printed Number of Runs 21, Test Value 72, Expected Runs 100.75. | z = -11.33528, p = 8.775171e-30. |
| V `runs_drop` | 72; 21; 99.38 | Printed Test Value 72, Number of Runs 21, Expected Runs 99.37563, rounded to 99.38. | z = -11.21089, p = 3.605401e-29. |
| V `runs_split` | 72; 21; 100.75 | Printed Test Value 72, Number of Runs 21, Expected Runs 100.75. | z = -11.33528, p = 8.775171e-30. |
| V `runs_mean` | 72.4; 21; 100.75 | This call prints its own Test Value 72.4, Number of Runs 21, Expected Runs 100.75. | z = -11.33528, p = 8.775171e-30. |
| V `runs_binary` | 21; 100.75; 72 | Printed Number of Runs 21 and Expected Runs 100.75; the printed coded Test Value is 0. The recorded above-target variable refers to 72 orders, also printed by the original target-threshold calls. | z = -11.33528, p = 8.775171e-30. |

## Supplementary printed evidence

These are descriptive summaries knitted from the unchanged business data. They supply details not printed by the proportion, association and Cochran test methods. Statistical conclusions above use the corresponding test output, not these summaries alone.

Email opens by customer segment (counts and shares).


``` r
with(campaign_responses, table(segment, opened_email))
```

```
##            opened_email
## segment      0  1
##   new       25 55
##   returning 41 79
```

``` r
with(campaign_responses, tapply(opened_email, segment, mean))
```

```
##       new returning
## 0.6875000 0.6583333
```

Retail share by region (counts and shares).


``` r
with(wholesale_customers, table(region, channel))
```

```
##         channel
## region   hotel_restaurant_cafe retail
##   lisbon                    59     18
##   porto                     28     19
##   other                    211    105
```

``` r
with(wholesale_customers, prop.table(table(region, channel), 1))
```

```
##         channel
## region   hotel_restaurant_cafe    retail
##   lisbon             0.7662338 0.2337662
##   porto              0.5957447 0.4042553
##   other              0.6677215 0.3322785
```

Above-median grocery spending by channel (counts and shares).


``` r
with(wholesale_customers, table(channel, grocery > median(grocery)))
```

```
##
## channel                 FALSE TRUE
##   hotel_restaurant_cafe   216   82
##   retail                    4  138
```

``` r
with(wholesale_customers, prop.table(table(channel, grocery > median(grocery)), 1))
```

```
##
## channel                      FALSE       TRUE
##   hotel_restaurant_cafe 0.72483221 0.27516779
##   retail                0.02816901 0.97183099
```

Campaign response counts and shares.


``` r
colSums(campaign_responses[c("promo_1", "promo_2", "promo_3")])
```

```
## promo_1 promo_2 promo_3
##      76      77      82
```

``` r
colMeans(campaign_responses[c("promo_1", "promo_2", "promo_3")])
```

```
## promo_1 promo_2 promo_3
##   0.380   0.385   0.410
```


## Chunk splits and prose additions

| File | Original chunk | Resulting chunks | Purpose |
|---|---|---|---|
| Vignette | `pair1` | `pair1`, `pair_all` | Separate lower-tail and all-alternatives tests, each with its own purpose and reading. |
| Vignette | `os_var` | `os_var`, `os_var_all` | Separate lower-tail and all-alternatives variance tests and interpretations. |
| Vignette | `runs1` | `runs1`, `runs_drop`, `runs_split`, `runs_mean`, `runs_binary` | Separate all five calls, including the changed mean threshold and dropped-threshold observations. |
| Vignette | `ts_prop1` | `prop_samples`, `ts_prop1` | Separate data preparation so the test has an immediately preceding purpose. |
| Vignette | `chi2` | `high_grocery`, `chi2` | Separate the derived category from the association test and add a purpose to each. |
| README | `cran-installation` | `cran-installation`, `development-installation` | Give each unevaluated installation call its own purpose. |

The vignette has 34 chunks and 30 test calls; the README has 11 chunks and six test calls. Every test call is now alone in its chunk, with a one-line prose purpose immediately before and a one-sentence reading immediately after. Calls with `alternative = 'all'` and single-call tables containing related statistics remain intact: splitting those printed tables would require changing the calls or printer code. Their primary comparison is interpreted once, using the relevant tail or omnibus result; the evidence table records supporting alternatives and related test rows. No output is suppressed.

Added purposes for package loading and data preparation, and defined typical spending as the geometric mean outside the readings. Removed political and non-business examples through the audit proposals. No download counts are present. `docs-dev` was already excluded by `.Rbuildignore`; added an exclusion for `.fx1-tmp` and ignored that scratch directory in `.gitignore`.

## Validation

The final README is built with `devtools::build_readme()` using a scratch source copy with identical package code; this keeps compiler objects and the temporary installation within `.fx1-tmp`. Its generated `README.md` is copied back to the worktree. The final vignette is then rendered with `rmarkdown::render()` against `.fx1-tmp/lib`, retaining HTML and Markdown under `.fx1-tmp/final`.

The first render exposed a Pandoc 3.12.1 deprecation for the math-rendering flag emitted by the installed rmarkdown version. The final render uses the already installed Quarto Pandoc 3.4, selected explicitly and placed first on PATH for child processes. No package source or output format was changed to address that environment issue. Final render log: `.fx1-tmp/render.log`; zero errors or warnings. R chunk code was compared with develop `1e3fb1e`, including comments and ignoring blank lines: all code matches exactly. `R/`, `tests/`, `man/`, `src/` and `data/` have no tracked changes.

The clean build and check used `git archive HEAD` at implementation commit `f761b015c1a84df9e9f4ca772a3bf79a33201677`. The pre-check `git status --porcelain` output was empty. The final amendment adds validation evidence and removes trailing spaces only in this report, which is excluded from the package; the checked package sources and generated README are identical to the final commit.

Commands, all inside the required heavy-slot wrapper:

```text
git archive --format=tar -o .fx1-tmp/checked-head.tar HEAD
tar -xf .fx1-tmp/checked-head.tar -C .fx1-tmp/check-source
R CMD build <worktree>/.fx1-tmp/check-source
R CMD check --no-manual --timings inferr_0.3.4.tar.gz
```

- Build elapsed: 21 seconds; vignette creation OK.
- Check elapsed: 70 seconds; exit code 0; status OK, with zero errors, warnings or check notes.
- Test process: 9.50 seconds elapsed (7.73 user, 1.64 system), as printed by `proc.time()` in `tests/testthat.Rout`.
- Test summary: 1,671 passes, zero failures or warnings, 42 skips. Of these, 33 are guarded as “On CRAN”; nine require source files unavailable at the installed test location. The skip details are preserved below.
- Direct worktree documentation test: 15 passing expectations, zero failures, warnings or skips; 0.64 seconds elapsed. This covers the changed README and build-ignore rule that the installed-package run skips.
- The source tarball contains `inst/doc/intro.html`, `inst/doc/intro.Rmd`, `inst/doc/intro.R` and `vignettes/intro.Rmd`. It contains neither `docs-dev` nor `.fx1-tmp`.
- Verification confirms all 30 printed vignette outputs match the baseline knit exactly after line-ending normalisation. Chunk splits and new prose do not change results.

Build log (`.fx1-tmp/build.log`):

```text
* checking for file 'F:/R/Packages/_worktrees/inferr-style/.fx1-tmp/check-source/DESCRIPTION' ... OK
* preparing 'inferr':
* checking DESCRIPTION meta-information ... OK
* cleaning src
* installing the package (it is needed to build vignettes)
* creating vignettes ... OK
* cleaning src
* checking for LF line-endings in source and make files and shell scripts
* checking for empty or unneeded directories
* building 'inferr_0.3.4.tar.gz'
```

Check log (`.fx1-tmp/check.log`):

```text
* using log directory 'F:/R/Packages/_worktrees/inferr-style/.fx1-tmp/check-run/inferr.Rcheck'
* using R version 4.6.1 (2026-06-24 ucrt)
* using platform: x86_64-w64-mingw32
* R was compiled by
    gcc.exe (GCC) 14.3.0
    GNU Fortran (GCC) 14.3.0
* running under: Windows 11 x64 (build 26300)
* using session charset: ASCII
* current time: 2026-11-28 18:38:47 UTC
* using option '--no-manual'
* checking for file 'inferr/DESCRIPTION' ... OK
* checking extension type ... Package
* this is package 'inferr' version '0.3.4'
* package encoding: UTF-8
* checking package namespace information ... OK
* checking package dependencies ... OK
* checking if this is a source package ... OK
* checking if there is a namespace ... OK
* checking for executable files ... OK
* checking for hidden files and directories ... OK
* checking for portable file names ... OK
* checking whether package 'inferr' can be installed ... OK
* used C compiler: 'gcc.exe (GCC) 14.3.0'
* used C++ compiler: 'G__~1.EXE (GCC) 14.3.0'
* checking installed package size ... OK
* checking package directory ... OK
* checking 'build' directory ... OK
* checking DESCRIPTION meta-information ... OK
* checking top-level files ... OK
* checking for left-over files ... OK
* checking index information ... OK
* checking package subdirectories ... OK
* checking code files for non-ASCII characters ... OK
* checking R files for syntax errors ... OK
* checking whether the package can be loaded ... OK
* checking whether the package can be loaded with stated dependencies ... OK
* checking whether the package can be unloaded cleanly ... OK
* checking whether the namespace can be loaded with stated dependencies ... OK
* checking whether the namespace can be unloaded cleanly ... OK
* checking loading without being on the library search path ... OK
* checking dependencies in R code ... OK
* checking S3 generic/method consistency ... OK
* checking replacement functions ... OK
* checking foreign function calls ... OK
* checking R code for possible problems ... OK
* checking Rd files ... OK
* checking Rd metadata ... OK
* checking Rd cross-references ... OK
* checking for missing documentation entries ... OK
* checking for code/documentation mismatches ... OK
* checking Rd \usage sections ... OK
* checking Rd contents ... OK
* checking for unstated dependencies in examples ... OK
* checking contents of 'data' directory ... OK
* checking data for non-ASCII characters ... OK
* checking LazyData ... OK
* checking data for ASCII and uncompressed saves ... OK
* checking line endings in C/C++/Fortran sources/headers ... OK
* checking compiled code ... OK
* checking installed files from 'inst/doc' ... OK
* checking files in 'vignettes' ... OK
* checking examples ... OK
* checking for unstated dependencies in 'tests' ... OK
* checking tests ...
  Running 'testthat.R'
 OK
* checking for unstated dependencies in vignettes ... OK
* checking package vignettes ... OK
* checking re-building of vignette outputs ... OK
* DONE

Status: OK
```

Test summary and skip details (`.fx1-tmp/check-run/inferr.Rcheck/tests/testthat.Rout`):

```text
== Skipped tests (42) ==========================================================
* On CRAN (33): 'test-anova.R:32:1', 'test-binom.R:81:1', 'test-binom.R:85:1',
  'test-chisq.R:90:1', 'test-chisq.R:94:1', 'test-chisqgof.R:143:1',
  'test-cochran.R:436:1', 'test-indttest.R:59:1', 'test-indttest.R:63:1',
  'test-indttest.R:67:1', 'test-indttest.R:71:1', 'test-levene.R:45:1',
  'test-mcnemar.R:35:1', 'test-os-vartest.R:76:1', 'test-os-vartest.R:80:1',
  'test-os-vartest.R:84:1', 'test-os-vartest.R:88:1',
  'test-paired-test.R:25:1', 'test-paired-test.R:32:1',
  'test-paired-test.R:39:1', 'test-paired-test.R:46:1', 'test-runs.R:76:1',
  'test-ttest.R:42:1', 'test-ttest.R:46:1', 'test-ttest.R:50:1',
  'test-ttest.R:54:1', 'test-two-prop-test.R:146:1',
  'test-two-prop-test.R:150:1', 'test-two-prop-test.R:154:1',
  'test-two-prop-test.R:158:1', 'test-two-var-test.R:45:1',
  'test-two-var-test.R:49:1', 'test-two-var-test.R:53:1'
* file.exists(bin) && file.exists(run) is not TRUE (1): 'test-docs.R:33:3'
* file.exists(desc) is not TRUE (1): 'test-docs.R:46:3'
* file.exists(rb) is not TRUE (1): 'test-docs.R:64:3'
* file.exists(rd) is not TRUE (5): 'test-docs.R:3:3', 'test-docs.R:13:3',
  'test-docs.R:55:3', 'test-rx25-fixes.R:263:5', 'test-rx25b-fixes.R:306:5'
* file.exists(rmd) && file.exists(md) is not TRUE (1): 'test-docs.R:24:3'

[ FAIL 0 | WARN 0 | SKIP 42 | PASS 1671 ]
>
> proc.time()
   user  system elapsed
   7.73    1.64    9.50
```

Direct source documentation test (`testthat::test_file("tests/testthat/test-docs.R", reporter = "summary", stop_on_failure = TRUE)`):

```text
docs: ...............

== DONE ========================================================================
   user  system elapsed
   0.56    0.03    0.64
```

The two compiler messages about `sqrt` appear in installation output, but `R CMD check` reports no code-analysis problems and no check notes. These messages are separate from the zero-warning final vignette render.

## Spelling and wording scans

Ran case-insensitive `rg` scans on all six changed files. Exact expressions and raw matches are retained in `.fx1-tmp/scans.json`.

- American-spelling candidates: no actual spelling violations. The suffix search matches the standard English words “size” and “sizes” in the vignette's calculator purposes. These words are valid in British usage. Their occurrences in this report, its evidence tables and quoted check output have the same explanation. No American-root matches occur in the teaching sources or generated README.
- Deficit and hype candidates: zero hits in all changed files, using the user's supplied terms and additional common variants.
- Download-count scan: zero hits in the two teaching sources and generated README. Matches in this report describe the absence of such counts and document the scan; they are not usage figures.
- Editorial prompts: zero remain in either teaching source. References to prompts in this report describe their replacement.
- `git diff --check`: passes after stripping trailing spaces from the copied supplementary output in this report. The printed values themselves are preserved.

## Follow-ups for Claude review

1. Review the rewritten readings against the evidence table, especially the negative independent-sample difference and its reciprocal ratio, the lower-tail examples, and the separate 72.4-order threshold.
2. Review the descriptive shares from the supplementary knit alongside the corresponding hypothesis-test output; the package's current printers omit those shares, so future printer work could expose them directly. This task deliberately preserves the printers and example calls.
3. The installed R compiler reports two pre-existing byte-compilation notes about the number of arguments to `sqrt` during installation. Inspect the `sqrt()` pipe steps in `R/ifr-ts-ind-ttest.R` in a separate change to establish whether these compiler messages need action; this writing task leaves package code intact.
4. The variance-ratio printer labels its ratio as standard deviations although its displayed F statistic is a variance ratio. The new reading uses printed group standard deviations and avoids repeating that label; review the printer label separately.
5. The runs printer's lower-side label uses a strict comparison even when threshold ties are retained. The new prose describes the actual above-versus-at-or-below grouping; review that label separately.
