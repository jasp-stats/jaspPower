# jaspPower (development version)

## Fixed
- Use signed, unrounded population effects and pointwise rejection probabilities in mean-test demonstrations, without claiming correct detection when the null hypothesis is true.
- Describe one-sided demonstrations with one critical line and avoid fixed left/right claims for the displayed sampling distributions.
- Normalize t-test demonstration densities on the signed effect-size scale, retain negative alternatives in view and use the selected z-test effect for plot limits.
- Use the defined baseline-rate variable in the experimental one-Poisson half-power text helper call.
- Prepare complete translatable Poisson explanations, correct text-only ratio null values and remove copied proportion wording. The Poisson UI choices remain disabled; numerical implementations and existing dispatch are unchanged.
- Keep mathematical Bayes-factor notation out of translation lookups while retaining translatable report prose and prior parameter descriptions.
- Respect the configured decimal mark in the small-probability bound in Bayes-factor reports.
- Use the selected effect direction for proportion-table boundaries, report unavailable boundaries as a table error, and mark rounded boundaries as approximate.
- Translate two-sample proportion explanations as complete sentences and preserve signed effects, selected roots and actual integer group sizes.
- Correct the two-sample proportion demonstration direction, lower-tail criterion and probability-density normalization.
- Keep proportion explanations available when no finite half-power point exists in the selected direction.
- Normalize the one-sample proportion demonstration curves as probability densities on the effect-size scale.
- Translate one-sample proportion explanations as complete sentences, preserve signed effects and selected two-sided direction, and show one approximate half-power point.
- Plot signed one-sample proportion effects with the correct lower-tail criterion and non-rejection region. Main power calculations are unchanged.
- Describe rounded two-sample variance power as an approximation at the displayed ratio and actual group sizes, without exact interval or minimum-design claims.
- Preserve near-null variance-ratio directions and unrounded values in two-sample variance explanations, and report conservative power bounds for the actual group sizes.
- Describe numerical 50% power points as approximate instead of exact miss-detection intervals.
- Respect the configured decimal mark in high-power table footnotes.
- Translate independent-samples t-test explanations as complete sentences and preserve effect direction, actual group sizes and consistent power bounds.
- Mark numerical 50% effect-size estimates as approximate in independent-samples t-test help.
- Use locale-aware, conservative high-power bounds in one-sample variance and independent-samples t-test help.
- Report achieved one-sample variance design power using the selected variance ratio, show that same ratio in the text, and round the claimed minimum percentage down.
- Preserve the direction and visible difference from one for near-null variance ratios in one-sample variance explanations.
- Translate one-sample variance explanations as complete sentences, show the full two-sided hypothesis, and describe more extreme ratios in either direction.
- Translate z-test and t-test power curves as complete explanations and describe increasing sample sizes in the sample-size curve.
- Correct one-sided z-test and t-test explanation formulas to use directional effects instead of absolute effect sizes; numerical calculations are unchanged.
- Translate z-test, one-sample t-test and paired t-test sampling-distribution explanations as complete sentences.
- Translate the shared power introduction and the one-sample z-test, one-sample t-test and paired t-test design summaries as complete sentences.
- Show the complete alternative hypothesis (variance ratio not equal to one) in the two-sided sensitivity explanation.
- Translate two-variance design, sampling-distribution and power-curve explanations as complete sentences.
- Localize power-analysis selector and result captions.
- Repair the variance-ratio plot note and its placeholder arguments.

# jaspPower Changelog

> **HOW TO READ AND UPDATE THIS CHANGELOG:**
> 
> This document follows a modified [Keep a Changelog](https://keepachangelog.com/) format adapted for the R/JASP ecosystem. Releases are listed in reverse chronological order (newest first).
> As an example see [jaspModuleTemplate](https://github.com/jasp-stats/jaspModuleTemplate/blob/master/NEWS.md)
> * **Adding New Changes (For Contributors):** All new commits should be logged at the very top of the file under the `# jaspPower (development version)` header. Place your bullet point under the appropriate category (`## Added`, `## Fixed`, etc.).
> * **Issue References:** Please reference the relevant GitHub Issue (if any) at the end of your line (e.g., `([Issue #19](https://github.com/jasp-stats/jaspModuleTemplate/issues/19)`). 
> * **Format Categories:** >   * **Added:** New template features, QML examples, or build tools.
>   * **Changed:** Updates to default configurations, boilerplate code, or dependencies. 
>   * **Fixed:** Bug fixes in the build pipeline, R wrappers, or QML layouts.
>   * **Deprecated / Removed:** Outdated template components or legacy code.


---

# jaspPower 0.98.1
## Changed
* The fixed and sequential Bayes factor options now use the evidence, stopping, and sample-size terminology shown in their forms and R syntax. Saved JASP analyses carry their selections forward.
* The analysis prior under H₀ is selected by distribution family. Directional tests show the restriction separately and use the same normal or beta parameters under both hypotheses.

# jaspPower 0.98.0
## Added
* One-sided analysis priors with a point null for z-test Bayes factor designs (normal, and normal-moment priors), in fixed and sequential designs and in the observed-data analysis.
* Sequential z-test designs with a one-sided normal prior can use either a point null or the directional null (θ ≤ θ₀ vs. θ > θ₀).

## Changed
* Updated bfpwr to version 0.3 (commit `cf36a7f`): sequential sample-size searches use the new bfpwr interface, z-test sequential designs are computed and reported on the original parameter scale, and results change slightly due to more accurate numerical defaults.
* Fixed-sample z-test designs now use the prior direction (default: greater). Previously the direction was hidden for z-tests and the calculations were always two-sided.
* One sample, paired, and independent samples z-tests have a Scale setting. Standardized (default) plans and analyses the standardized mean difference (Cohen's d) like the t-tests, with the standard deviation treated as known; observed data take the same inputs as the t-tests and use the observed standard deviation. Raw keeps the previous behaviour: mean (differences) in the units of the outcome with a known standard deviation. Breaking change: z-test analyses saved with a known standard deviation other than 1 must select Raw.
* Normal-moment analysis priors default to a mode of 0.5 (mode 0.5, or spread 0.354 = 0.5/√2), matching the default point analysis prior and design priors.
* Power analysis: the effect direction of the synthetic dataset now defaults to greater (x̄₁ > x̄₂ or x̄ > μ₀), matching the positive effect size and the one-sided alternative, like the other direction defaults in the module.

## Fixed
* GUI and backend improvements and fixes

---

# jaspPower 0.97.1
## Changed
* Simplified general z-test Bayes factor designs to use a specified unit information standard deviation (UISD), with sample-size schedules for sequential designs.
* Clarified sequential-design explanations and stopping-boundary labels, and included UISD in general z-test reports.

## Fixed
* Improved precision and spending-function formatting in generated R code.
* Improved prior-plot legends.
* Corrected a Spanish translation placeholder.

---

# jaspPower 0.97
## Added
* Group Sequential Design
* Bayes Factor Design
* Bayes Factor Sequential Design

---


# jaspPower 0.96.6
## Added
* Fixed a bug in the power demonstration graph of the one sample z-test. Now n correctly determines the precision (width) of the distributions, making the visual consistent with the numerical result.  
