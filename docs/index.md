# menstrualcycleR ![menstrualcycleR logo](https://github.com/user-attachments/assets/0502430c-75d9-4fdb-9b59-f3bafd16bb9c)

`menstrualcycleR` implements Phase-Aligned Cycle Time Scaling (PACTS):
it turns daily diary data into a continuous, phase-aligned cycle-time
variable, so the menstrual cycle can be modeled as a continuous
predictor.

## Install

From CRAN (<https://CRAN.R-project.org/package=menstrualcycleR>),
vignettes included:

\
[`install.packages`](https://rdrr.io/r/utils/install.packages.html)`(``"menstrualcycleR"``)`\
[`library`](https://rdrr.io/r/base/library.html)`(`[`menstrualcycleR`](https://menstrualcycler.clearlabresearch.com/)`)`

The development version is on GitHub:

\
`remotes``::`[`install_github`](https://remotes.r-lib.org/reference/install_github.html)`(``"eisenlohrmoullab/menstrualcycleR"``, build_vignettes ``=`` ``TRUE``)`

## Quick start

[`pacts_scaling()`](https://menstrualcycler.clearlabresearch.com/reference/pacts_scaling.md)
is the main function: give it a long-format diary (one row per
person-day) with menses and ovulation markers, and it returns the same
data with cycle-time columns added.

\
`# cycledata is a small example dataset bundled with the package`\
`scaled`` ``<-`` `[`pacts_scaling`](https://menstrualcycler.clearlabresearch.com/reference/pacts_scaling.md)`(`\
`  ``cycledata``,`\
`  id      ``=`` ``id``,`\
`  date    ``=`` ``daterated``,`\
`  menses  ``=`` ``menses``,`\
`  ovtoday ``=`` ``ovtoday`\
`)`\
\
`# cyclic_time / cyclic_time_impute / cyclic_time_ov / cyclic_time_imp_ov are the`\
`# columns to model -- see ?pacts_scaling for what each one covers`\
[`head`](https://rdrr.io/r/utils/head.html)`(``scaled``[``, `[`c`](https://rdrr.io/r/base/c.html)`(``"id"``, ``"daterated"``, ``"cyclic_time"``, ``"cyclic_time_impute"``)``]``)`

**One default worth knowing.** The 21–35 day `lower_cyclength_bound` /
`upper_cyclength_bound` gate **ovulation imputation**, not which cycles
get scaled: a cycle with a confirmed ovulation is scaled whatever its
length, gated by its phase lengths instead. This differs from how Nagpal
et al. (2025) Section 2.1.1 describes it.
[`summary_ovulation()`](https://menstrualcycler.clearlabresearch.com/reference/summary_ovulation.md)
reports how many of your cycles fall outside 21–35 days.

## Learn more

- [Tutorial](https://menstrualcycler.clearlabresearch.com/articles/menstrualcycleR-overview.html),
  including GAMM modeling of the cycle-time variables (also
  [`vignette("menstrualcycleR-overview")`](https://menstrualcycler.clearlabresearch.com/articles/menstrualcycleR-overview.md))
- [Visual
  explainer](https://menstrualcycler.clearlabresearch.com/pacts-explainer.html):
  why cycle-day counting misaligns hormones, and how PACTS realigns them
- [Shiny app](https://menstrualcycledata.shinyapps.io/shiny/)
- [Annotated bibliography](https://menstrualcycler.base44.app) of papers
  that cite, apply, or extend PACTS
- [Changelog](https://menstrualcycler.clearlabresearch.com/news/index.html)

## How to cite

> Nagpal, A., Schmalenberger, K. M., Barone, J. C., Mulligan, E.,
> Stumper, A., Knol, L., Failenschmid, J., Kiesner, J., Peters, J. R., &
> Eisenlohr-Moul, T. A. (2025). Studying the menstrual cycle as a
> continuous variable: Implementing Phase-Aligned Cycle Time Scaling
> (PACTS) with the `menstrualcycleR` package.
> *Psychoneuroendocrinology*, 107584.
> <https://doi.org/10.1016/j.psyneuen.2025.107584>

Or run `citation("menstrualcycleR")` for plain-text and BibTeX.

## Use of AI coding tools

The package and the PACTS method were created by Anisha Nagpal and Tory
Eisenlohr-Moul without AI tools; Anisha Nagpal’s contributions all
predate any AI use. Since May 2026, the maintainer (Dr. Eisenlohr-Moul)
has used AI coding tools for debugging, documentation, and release
preparation; each such commit is marked in the history. AI tools are not
authors, and Dr. Eisenlohr-Moul reviewed and is responsible for every
change.
