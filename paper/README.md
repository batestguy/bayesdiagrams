# Tutorial article (draft, not yet submitted)

`tutorial.qmd` makes `tutorial.docx`. Every figure, and every number reported from a model, is computed when the file is built.

    quarto render tutorial.qmd

This needs JAGS and the R packages bayesdiagrams, brms, coda, knitr, lme4, ragg, rjags and rmarkdown. The first build downloads the APA citation style. `alt-text.lua` attaches the description of each figure for screen readers. `reference.docx` sets the font (pandoc's standard template with Times New Roman).

Items in square brackets are still to be filled in by the author.

## Where the claims come from

| Claim | Source |
|---|---|
| 55.6% of 99 articles did not report prior settings | Kruschke (2021), introduction, citing van de Schoot et al. (2017). Taken from Kruschke; the original was not checked. |
| What the reporting guidelines ask for | Kruschke (2021), Table 1, step 1 |
| "incomplete at best" | Kruschke (2013), first paragraph |
| "quite tricky to make" | Baath (2013), first paragraph |
| Default priors, 288.7 and 59.3 | brms, computed in the file and inserted in the text |
| The intercept prior applies at the mean of Days (4.5) | brms documentation of `set_prior`; the mean is checked when the file is built |
| 96% of gamma(0.01, 0.01) lies below 1 | `pgamma(1, 0.01, 0.01)`, computed in the file |
| Training and baseline days in the sleep data | Help page of `lme4::sleepstudy` |
| Improvements suggested for such diagrams | Campitelli and Macbeth (2014), abstract only |
| All R-hat below 1.01 | Checked when the file is built, which stops if it fails |
| Posterior medians and standard deviation of the scores | JAGS, computed in the file with fixed seeds |
| 39 models drawn, no fault found | `data-raw/check-book-models.R`, run on 26 December 2026 |
