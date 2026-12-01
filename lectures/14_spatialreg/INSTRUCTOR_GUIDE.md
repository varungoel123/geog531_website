# GEOG 531: spatial regression teaching guide

## Start here

This bundle contains a 30-minute Quarto reveal.js lecture and a 30-minute class demo. Use the slide deck first, then open the demo in Posit Cloud. Sources include the earlier lab's original continuous outcome, county effects, and spatial-error process. The supplied data are its audited clean data, not the outcome variant used for interaction exercises.

**Verification limit:** the live course URL could not be retrieved from this environment. Continuity was checked against the saved `GEOG531_SC_Heat_OLS_to_Spatial.qmd` version 1 and its clean data. If you changed the published generator or outcome since then, compare the opening values before teaching. No original lab file was modified.

**R and Quarto are absent in this environment.** The R source was structurally checked and the documented sphet return ordering was checked against its source. The original OLS values and the second experiment's ML point estimates were independently reproduced in Python. This does not substitute for a native R render, and no native sphet output is claimed. Before class, install packages and render the demo in Posit Cloud. Its fail-fast coefficient-order check will catch an incompatible sphet return layout. Retain warnings for review.

## Files and use

- `01_spatial_regression_slides.qmd`: reveal.js source. Keep `slides.css` and `assets/` next to it. Render with Quarto.
- `01_spatial_regression_slides.html`: prebuilt reveal.js viewing copy with embedded figures/CSS. It loads reveal.js from a CDN and requires internet access. It is a Pandoc viewing build, not a native Quarto render.
- `01_slides_handout.html`: offline readable slide content, useful if the CDN is blocked.
- `02_spatial_regression_demo.qmd`: standalone runnable demo with embedded clean CSV data. The data block and supplied arithmetic are folded. This file alone is enough for the demo after package installation.
- `02_spatial_regression_demo.R`: equivalent runnable R script, with installation and optional simulation chunks disabled.
- `heat_health_clean.csv`: optional readable copy of the embedded data.
- `numerical_reference.json` and `validate_reference.py`: independent Python QA, not a substitute for native R checks.

In the Posit Cloud Console, install once:

```r
install.packages(c("tidyverse", "broom", "sandwich", "lmtest", "spdep", "sphet", "spatialreg", "knitr", "rmarkdown"))
```

Then open each `.qmd` and click Render. Quarto CLI equivalents:

```bash
quarto render 01_spatial_regression_slides.qmd
quarto render 02_spatial_regression_demo.qmd
```

Do not render every previous lab first or reuse potentially changed in-memory objects. This demo restores the exact clean records itself. Dense 736-by-736 matrix operations are modest but can take several seconds on small Cloud instances. Prepare a rendered demo before class; package compilation can take much longer than the exercise. Keep the optional impact uncertainty simulation for after class. If time is tight, show `summary(sem)` and the main comparison, and narrate rather than execute the filtered-innovation display.

## Lecture timing: exactly 30 minutes

Title and reference slides have no separate speaking allocation. Numbered references below count content slides after the title.

| Content slides | Topic | Minutes |
|---|---|---:|
| 1 | Return to heat–health question | 1 |
| 2–3 | Residual maps and county fixed effects | 4 |
| 4–6 | Mean versus covariance, OLS consequences, prior estimates | 6 |
| 7–8 | Weights and residual dependence | 4 |
| 9–12 | Spatial error, spatial lag, feedback, interpretation | 8 |
| 13 | Competing explanations | 2 |
| 14 | Demo plan | 1 |
| 15 | What counts as improvement | 2 |
| 16 | Exit questions | 2 |
| **Total** | | **30** |

Speaker notes are in `::: notes` blocks. In the reveal.js viewing copy, use the S key for presenter notes when the browser supports the notes plugin. The Pandoc preview may not include that plugin; the notes remain available in the Quarto source. Treat questions as replacements for some narration, not extra lecture blocks.

## Demo timing and expected discussion

**0–5 minutes: restore OLS.** Recover .243 without county FE and .162 with county FE. The mean is now correctly specified in the invented world. Red/blue residual clusters remain. Students should distinguish within-county mean adjustment from error covariance.

**5–10 minutes: W and residual similarity.** For a side-sharing grid, each interior neighbor gets 1/4. Edge nodes average fewer neighbors. County borders do not break links. Check data/weights alignment. Describe I=.483 before county FE and .232 after FE. Avoid a naive p-value under heteroskedasticity and fitted residuals. A positive I does not identify which model is causal.

**10–18 minutes: robust spatial error.** Read the heat row from `summary(sem)`. The display compares OLS ordinary, OLS HC3, and spatial GM uncertainty while retaining county effects. Ordinary SE=.01134 and HC3 SE=.01549; coefficients are identical for these two OLS calculations. The sphet estimate is computed live and is not prefilled. It need not match an oracle GLS number or the true .18 exactly. A smaller/wider interval is not a success criterion. The original simulation has dependent, heteroskedastic errors, so `sphet::spreg(..., model="error", het=TRUE)` is deliberate. Do not silently substitute default equal-variance `errorsarlm()` on Part A.

For the innovation check, reconstruct the SEM raw disturbance as observed minus X times its regression coefficients, then subtract the fitted neighboring-disturbance component. Raw disturbances may remain correlated by design. Estimated innovations should look less structured, without requiring I=0. Keep unequal innovation variance allowed.

**18–27 minutes: outcome feedback.** The new outcome is an arbitrary continuous index. Retain the same predictors and county indicators. Homogeneous independent innovations make `spatialreg` ML comparisons appropriate here. In this simulation, lag should beat OLS by AIC. It can also fit better than SEM, but do not claim the AIC ranking proves feedback in real data. Do not compare AIC to Part A's GM fit or to a different outcome.

Independent maximum-likelihood reference for Part B (same deterministic normal draws, double-precision CSV):

| Quantity | Approximate value |
|---|---:|
| OLS heat slope | .1819 |
| OLS AIC | 2043.73 |
| SEM AIC | 2015.61 |
| SLM AIC | 1866.27 |
| Fitted lag parameter | .3986 |
| SLM structural heat coefficient | .1843 |
| Average direct heat impact | .1927 |
| Average indirect heat impact | .1137 |
| Average total heat impact | .3064 |
| OLS residual I | .1173 |
| SLM innovation I | −.0456 |

These are independent Python ML computations, not package execution. Small implementation differences are possible. The known generating structural coefficient is .18, feedback .45, and total .3273. The sample's OLS slope happens to be near the structural coefficient; that does not make it an estimate of the full feedback response. This is an especially useful contrast: **do not decide interpretation by numerical similarity**.

**27–30 minutes: exit discussion.** County FE adjust a mean baseline. SEM accommodates connected disturbances under exogeneity. SLM specifies outcome feedback and needs impacts. Neither repairs omitted confounding automatically. For a final project, students should justify neighbors, improve mean specification, discuss dependence, and distinguish substantive mechanism from diagnostic evidence.

## First- and second-order effects: wording to keep precise

First order concerns E(Y|X), the mean. Second order concerns covariance/dependence around that mean. County FE, poverty, and curved impervious cover contribute to the mean. SEM is a useful second-order extension if its disturbances are mean-zero given X. SLM affects both the reduced-form mean and covariance through the connected system. Avoid labeling SEM as “second order” and SLM as “first order” as though each fits only one category. Also avoid confusing these terms with first/second rings of neighbors or linear/quadratic regressors.

## Common student answers to correct

- “Spatial correlation always biases OLS.” Distinguish exogenous correlated errors from omitted mean structure or outcome feedback.
- “HC3 solved the spatial problem.” HC3 does not generally allow cross-observation covariance.
- “Moran's I told us to fit a lag model.” I describes pattern for a W, not the mechanism.
- “The error parameter is a heat effect.” It describes disturbance dependence.
- “The lag coefficient is the full exposure effect.” Use direct/indirect/total impacts.
- “All residuals must have zero I after SEM.” Raw disturbances are correlated by model design; inspect filtered innovations.
- “Lower AIC establishes causality.” It only compares eligible fit–complexity candidates on the same response and rows.
- “We should give neighboring health to lm().” Simultaneity makes that predictor endogenous.

## Optional extension if students finish early

Discuss what a queen-neighbor graph changes. Do not add a required extra fit to the 30-minute class. Sensitivity to W deserves substantive interpretation, not selection of whichever graph gives significance. Spatial GLMs and hierarchical models are outside this session's scope.
