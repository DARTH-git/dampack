# dampack (development version)

## New features

- `plot.psa()` gains `xtrans` and `ytrans` to put the effectiveness and cost axes on, for example, a log scale. The ellipses are computed on the transformed scale, so they keep their shape instead of breaking where they cross zero; values a log axis cannot show give an informative error (#201).
- Plot arguments are more consistent across methods (#214): `plot.owsa()` and `plot.exp_loss()` take `linewidth` (as in ggplot2); `plot.owsa()` and `plot.twsa()` gain `xlim` and `ylim`, and `owsa_opt_strat()` gains `xlim`; `effect_units` defaults to `"QALYs"` in every plot, and willingness-to-pay labels use its singular ("$/QALY"). The naming rules are recorded in an API style section of `CONTRIBUTING.md`.
- The currency of a `psa` object now carries through to its analyses: `ceac()`, `calc_exp_loss()`, `calc_evpi()`, `calc_evppi()`, `calc_evsi()`, and `calculate_icers_psa()` keep it, and their `plot()` and `print()` methods use it unless `currency` is given. `plot.ceac()` gains `effect_units` (#203).
- New `calculate_ce_ref()` and `calculate_ce_ref_psa()` compare every strategy with a reference strategy chosen by the user, such as the standard of care: the difference in cost and effect from the reference, the cost-effectiveness ratio (CER) of that difference, and the status relative to the reference ("Dominant", "Dominated", "More costly, more effective", "Less costly, less effective", or "Equivalent"). With `wtp`, they add the net monetary benefit and its difference from the reference. From a PSA, `uncertainty = TRUE` adds 95% intervals for the differences and the proportion of samples in each quadrant of the incremental cost-effectiveness plane and, with `wtp`, the proportion that is cost-effective compared with the reference. `plot()` draws the incremental plane centered at the reference, with a segment to each strategy and an optional willingness-to-pay line. These comparisons complement, and do not replace, the fully incremental analysis of `calculate_icers()`, which HTA guidelines require; the documentation cites the NICE, CDA-AMC, and Zorginstituut Nederland guidelines (#209).
- `plot.icers()` gains `incremental = TRUE`, which plots the incremental cost-effectiveness plane with the first non-dominated strategy (the least costly strategy on the frontier) at the origin, and `wtp`, which draws a willingness-to-pay line through that strategy. `plot.psa()` gains `wtp` for the same line, drawn through the reference strategy or, without one, through the least costly strategy (#209, #202).
- `calculate_icers()` and `calculate_icers_psa()` gain `wtp`, which adds the net monetary benefit (`NMB`) of each strategy, and `nhb = TRUE`, which also adds the net health benefit (`NHB`) (#200).
- `calculate_icers()` gains `currency`, which `print.icers()` and `plot.icers()` use (#203).
- New `bcea_to_psa()` and `psa_to_bcea()` convert between BCEA objects (`BCEA::bcea()`) and dampack `psa` objects, so an analysis can move between the two packages. BCEA is a suggested package, needed only for `psa_to_bcea()`. Thanks to Eline Krijkamp for the suggestion (#204).
- `print.icers()` prints a formatted ICER table, with options for the currency symbol and the number of digits (#184, #171).
- `plot.psa()` gains a `ref_str` argument that plots the PSA on the incremental cost-effectiveness plane relative to a chosen reference strategy (#188).
- `summary.psa()` gains a `ref_str` argument, like `plot.psa()`. It adds the mean differences in cost and effect from the reference strategy (`meanIncCost`, `meanIncEffect`) and, with `calc_sds = TRUE`, their standard deviations across the PSA samples (`sdIncCost`, `sdIncEffect`), computed sample by sample (#209).
- Plotting functions now default to an accessible, colorblind-friendly palette (`col = "access"`, based on viridis). The previous palettes remain available as `col = "full"` and `col = "bw"`.
- Added `cancer_psa_data`, PSA output from an illustrative model of three cancer treatments (chemotherapy, radiation, surgery). It is now the example dataset used throughout the examples, tests, and vignettes.
- Added `df_example_psa_elc`, a de-identified six-strategy PSA sample whose cost-effectiveness frontier switches optimal strategy three times. It is useful for exercising CEAC and expected loss curve functions, which behave differently when the frontier switches more than once (#180).
- Added a package overview help page, `?dampack` (#150).
- New "Get started" vignette, `vignette("dampack")`: a five-minute tour from a PSA to ICERs, CEACs, expected loss curves, and the EVPI. The pkgdown site lists the other vignettes in reading order (#216).
- The deterministic sensitivity analysis vignette (`vignette("dsa_generation")`) shows a tornado diagram of the one-way analysis with `owsa_tornado()`, comparing two strategies with `select_str`, and explains how to read it (#185).
- The deterministic sensitivity analysis vignette (`vignette("dsa_generation")`) adds a section showing how to wrap plain data frames with `create_dsa_oneway()` and `create_dsa_twoway()`, convert them with `owsa_from_dsa()` and `twsa_from_dsa()`, and plot them with `plot()`, `owsa_tornado()`, and `owsa_opt_strat()` (#220).

## Superseded

- `ceac()` now takes the `psa` object first, like `calc_exp_loss()` and `calc_evpi()`: `ceac(psa, wtp)`. The old positional order `ceac(wtp, psa)` still works but gives a soft deprecation warning; named arguments work in either order (#214).
- `owsa()` and `twsa()` are deprecated in favor of `owsa_from_psa()` and `twsa_from_psa()`, which derive one-way and two-way sensitivity analyses from a PSA, and `owsa_from_dsa()` and `twsa_from_dsa()`, which do the same for a deterministic analysis built with `create_dsa_oneway()` or `create_dsa_twoway()`. `run_owsa_det()` and `run_twsa_det()` work as before. The old functions still work, on both PSA and deterministic objects, with a soft deprecation warning that names the right replacement (#285).
- `plot.owsa(size = )` and `plot.exp_loss(lsize = )` are deprecated in favor of `linewidth`; the old arguments still work, with a soft deprecation warning (#214).
- `example_psa` and `example_psa_obj` are superseded by `cancer_psa_data`, which contains the same PSA samples. Both remain available for backward compatibility and will be removed in dampack 2.0. They are now rebuilt from `cancer_psa_data` when the package is installed, so the samples are stored only once.

## Breaking changes

- `calc_evsi()` now computes the EVSI in net monetary benefit by default (`outcome = "nmb"`), like `calc_evpi()` and `calc_evppi()`. It used to default to net health benefit, so its results were in health units while EVPI and EVPPI were in currency. Code that relied on the default must set `outcome = "nhb"` to get the previous results (#271).
- Strategy names are now kept exactly as provided in `make_psa_obj()`, `create_dsa_oneway()`, `create_dsa_twoway()`, and the objects built from them, so names such as "Standard of care" appear unchanged in tables and plot legends. Previously they were converted with `make.names()` (to `Standard.of.care`) with a warning. Code that refers to the converted names must use the original ones, for example `psa$cost[["Standard of care"]]` instead of `psa$cost$Standard.of.care`. Strategy names must be unique and not missing or empty, and a wrong number of names now gives an informative error (#208).
- `summary.ceac()` renames its third output column from `cost_eff_strat` to `optimal_strategy`. Code that refers to the old column name with `$cost_eff_strat` must be updated (#173).
- dampack now requires R 4.2.0 or later. Current versions of its dependencies need at least R 4.1.3 (triangle), and CRAN only accepts R bounds of the form x.y.0.
- dampack now requires ggplot2 3.5.0 or later and scales 1.3.0 or later, for ggplot2's `transform` argument and `scales::new_transform()` (#211).

## Bug fixes

- `plot()` on the result of `calc_evppi()` no longer fails with "argument is of length zero" once the voi or BCEA package is loaded (BCEA loads voi, and `psa_to_bcea()` loads BCEA). Both packages register a `plot.evppi()` method that replaced dampack's. `calc_evppi()` now returns an object of class `"dampack_evppi"`, which still inherits from `"evppi"`, and its plot method is `plot.dampack_evppi()`; `?plot.evppi` still finds its help page. EVPPI objects saved with an earlier version of dampack keep only the class `"evppi"`; recompute them, or add the class with `class(x) <- c("dampack_evppi", "evppi")`, to plot them.
- `owsa()` and `twsa()` now use `effectiveness` when a `psa` or DSA object also has an `other_outcome`. They used to replace `effectiveness` with `other_outcome` whenever it was present, so `outcome = "eff"` returned the other outcome, and `"nmb"`, `"nhb"` and the losses combined the costs with it. `other_outcome` is still used when there is no `effectiveness`, as in the objects returned by `run_psa()`, `run_owsa_det()` and `run_twsa_det()`. Thanks to Chen-Yang Su for reporting and fixing it (@chenyangsu, #273, #274).
- The `calc_evsi()` help page now describes the Gaussian approximation method in a Details section, and calls `n0` the effective prior sample size (the number of observations that the current information about a parameter is worth) instead of the initial sample size, with how to obtain it from conjugate priors. The title of Jalal and Alarid-Escudero (2018) is corrected in the `calc_evppi()` help page and the value of information vignette (#270).
- EVPPI and EVSI computed from net health benefit (`outcome = "nhb"`) are in health units, and their plots are now labeled with `effect_units` (e.g., "EVSI (QALY)") instead of a currency (#203).
- `plot.psa(ref_str = )` now works when there are only two strategies; it used to fail with "'dims' cannot be of length 0" (#209).
- `calc_evppi()` and `calc_evsi()` with three or more parameters now include all the interactions between them. The metamodel was `s()` of each parameter plus a single `ti()` of all of them, which leaves out every lower-order interaction, so EVPPI and EVSI could be severely underestimated (for a net benefit of `a * b` and `params = c("a", "b", "c")`, EVPPI was 0.047 instead of 0.318). The metamodel now has `s()` of each parameter and `ti()` of every subset of two or more of them, which for two parameters is the metamodel used before. When it would have more than 500 coefficients (four or more parameters with the default `k`), interactions among three or more parameters are left out with a warning. Multi-parameter `calc_evppi(type = "poly")` was additive, with no interactions at all; it now uses all polynomial terms up to total degree `poly.order`. **Results for three or more parameters, and for polynomial metamodels of two or more, will differ, because they are now correct** (#269).
- `calc_evsi()` now matches a named `n` and `n0` to `params` by name. Names used to be ignored and values were matched by position, so a named vector in a different order than `params` gave a wrong EVSI without warning. A named vector that misses a parameter or names an unknown one, or an unnamed vector of the wrong length, now gives an informative error. The internal Gaussian approximation also now identifies each smooth's parameter by name and tensor-product smooths by class, as in the maintained code of Jalal and Alarid-Escudero (2018) (#265).
- `calc_evppi()` and `calc_evsi()` with two or more parameters and the default `k = -1` now fit mgcv's default metamodel, `s()` of each parameter plus their `ti()` interaction, as in Jalal and Alarid-Escudero (2018). The default used to be replaced by `k = 3` with the warning "k has been set to its minimum value of 3", so dampack could not reproduce the published method. **Multi-parameter EVPPI and EVSI with the default `k` will differ** (for the paper's two-parameter example, EVPPI is now $2,879, as published, instead of $2,905). Warnings about `k` are now given once per call instead of once per strategy and willingness-to-pay threshold (#266).
- The net health benefit at a willingness-to-pay threshold of 0, which is not defined, now gives an informative error. `calc_evsi(outcome = "nhb")`, `calc_evppi(outcome = "nhb")`, and `metamodel()`, `owsa()` and `twsa()` with the NHB used to fail at `wtp = 0` with errors from the model fitting, such as mgcv's "Not enough (non-NA) data to do anything meaningful" (#267).
- `plot.exp_loss()` with its default log-scale y axis (`log_y = TRUE`) now labels every order of magnitude. Its evenly spaced default breaks used to bunch up at the top of the log axis and leave the lower curves without any labels.
- The `hund_strat` help page now describes the data (simulated costs and QALYs for 100 hypothetical strategies) and its columns, with an example. Typos in several help pages are fixed (#219).
- `plot.psa(center = FALSE)` no longer warns "No shared levels found between `names(values)` of the manual scale and the data's fill values" when it is drawn. The fill scale is now added only when the center points that use it are.
- `plot.owsa(col = "bw")` now draws each strategy with its own line type; all strategies used to share one line type and could not be told apart (#176).
- `metamodel()` now names invalid parameters in its error message, including when called through `calc_evppi()` and `calc_evsi()` (#177).
- `gen_psa_samp()` now accepts the documented `"value, weight"` parameterization for `"bootstrap"` distributions. It used to be dropped silently, which shifted the parameterization of every later parameter by one position. **Samples from calls with a bootstrap parameter before other parameters will differ, because they are now correct.** Unknown distributions or parameterizations, and `params`, `dists`, `parameterization_types`, and `dists_params` of different lengths, now give informative errors instead of being dropped silently (#175).
- `calculate_icers()` with a single strategy now returns a valid `icers` object, with the same columns as for several strategies (`Status` is `"ND"` and the incremental columns are `NA`), so `plot()` and `print()` work on it (#183).
- Plots that choose an accessible palette from the number of groups (`owsa_tornado()`, `owsa_opt_strat()`, `plot.twsa()`, and the value-of-information plots) no longer fail on ggplot2 versions before 4.0 with "no applicable method for `@` applied to an object of class 'ggplot_built'" (#198).
- `calculate_icers()` with no strategies now gives an informative error instead of "missing value where TRUE/FALSE needed", and its documentation no longer describes a reference-strategy option that does not exist (#178).
- `ceac()`, `calc_exp_loss()`, and the expected value of perfect information no longer pick the optimal strategy at random among strategies whose net benefits differ by less than a relative 1e-5 (for example, a few dollars at a scale of $1,000,000). `max.col()`'s default `ties.method = "random"` treated these as ties; comparisons are now exact, and exact ties go to the first strategy. Results for such near-tied strategies change and are now reproducible (#167).
- `metamodel()`, and the functions that use it (`owsa_from_psa()` and `twsa_from_psa()` on a PSA, `calc_evppi()`, `calc_evsi()`), now work with strategy names that are not syntactically valid R names (#208).
- `owsa_opt_strat()` plots now draw one bar per range in which a strategy is optimal, and adjacent bars meet halfway between parameter values, so the bars line up with the switch points on the axis. Before, each bar covered only the values where its strategy was observed optimal (leaving gaps), and a strategy optimal in two separate ranges got a single bar spanning both. The data returned with `return = "data"` is unchanged (#67).
- `summary.ceac()` no longer returns duplicated, mislabeled, and `NA`-range rows when the cost-effectiveness frontier switches optimal strategy two or more times. It now returns one row per interval (#173).
- `run_psa()` no longer drops the first parameter of a PSA sample that was not created by `gen_psa_samp()`; it removes only the `nsamp` sample-number column that `gen_psa_samp()` adds. When `FUN` fails on the PSA parameters, `run_psa()` now stops with "FUN is not well defined ..." followed by `FUN`'s own error; that check never ran before (#174).
- The y-axis label of the CEAC plot now correctly describes what is plotted (#165).
- `twsa()` on a `dsa_twoway` object now works without an explicit `outcome`; it used to fail with "'arg' must be of length 1" (#210).
- `make_psa_obj()` and the DSA constructors now name the columns of `other_outcome` after the strategies, like `cost` and `effectiveness` (#210).
- When `FUN` fails on the base case, `run_owsa_det()` and `run_twsa_det()` now stop with "FUN is not well defined ..." followed by `FUN`'s own error; that check never ran before (#210).
- `plot.exp_loss(col = "bw")` now uses `lsize` for the line width and no longer warns about an unused color scale (#210).
- `owsa_tornado()` no longer omits parameters whose minimum value is negative (#166).
- Code hygiene throughout the package: progress bars in `run_owsa_det()` and `run_twsa_det()` are now closed, loops handle zero-length inputs (for example, `calc_evpi()` with an empty `wtp` returns an empty result), deprecated `trans`/`scales::trans_new()` are replaced by ggplot2's `transform` and `scales::new_transform()`, `cor()` is imported, and the `rdirichlet()` documentation is fixed. Thanks to @IG-ABHINAV for this contribution (#211, #224).
- Fixed a pointer in the PSA vignette to a vignette that no longer exists (#168).
- `citation("dampack")` now returns a single, current entry built from the package's DESCRIPTION; it used to also return a stale entry for version 1.0.1 (#213).
- Every exported function now has a runnable example, and several help pages have corrected titles, links, and keywords (#212).
- The author list is updated for 1.1.0: David U. Garibay-Treviño becomes an author, Eline Krijkamp, Petros Pechlivanoglou and Hawre Jalal join as authors, Szu-Yu Zoe Kao and Michael Fairley are listed as contributors, and the three NIH institutes that funded dampack are listed as funders with their award numbers (#213).
- The author list of darthgroup members was not correct and updated. In addition, we reorganized the readme and citation.(#283)

# dampack 1.0.2.1000

## New features

- Added `calculate_icers_psa()`, which computes ICERs from a PSA object with uncertainty intervals (#160).
- `plot.owsa()` and `plot.twsa()` gain an argument to plot specific points, such as base-case values, on top of the default plot (#155).
- `number_ticks()` is now exported (#158).

## Minor improvements

- Code updated to pass lintr style checks, to current dependency versions, and to the current grammar of ggplot2 and dplyr; minor grammar fixes in documentation.

# dampack 1.0.1

## Bug fixes

- Compatibility fix for ggplot2 3.3.1: `scale_fill_discrete()` and `scale_color_discrete()` are now differentiated in `add_common_aes()`. The previous version caused an error with ggplot2 3.3.1.

# dampack 1.0.0

- Initial CRAN submission.
