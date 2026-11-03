# Analysis reports

Design and analytics choices behind the Quarto reports in `./analysis`, as a
starting point for new work. This describes methods only, no results: rerun
the code for the current numbers.

The visualisation and code sections are the **target best practices** for all
reports. Older reports (e.g. `ai-eval.qmd`) don't follow all of them yet; align
them when working on those reports.

## Files

- `analysis/ai-eval.qmd`: AI – human concordance. Can the AI replace human
  reviewers?
- `analysis/core-faculty.qmd`: did evaluations by core faculty improve after the
  core faculty program started?
- `analysis/notes.md`: to-dos and ideas for further analyses (e.g. AI
  test–retest repeatability)
- `R/analysis.R`: `review_scores()`, the shared quality score calculation
- `inst/narrate.sql`: database schema

## Data

- Database: `local/narrate.db` (SQLite), opened with
  `dbGetConn(ifelse(interactive(), "local/narrate.db", "../local/narrate.db"))`
  so the code works both interactively (repo root) and when rendering (from
  `analysis/`). Always close with `dbFinish(conn)` in the last chunk
- Unit of analysis: **formative** clerkship evaluations only
  (`evaluation.summary_flg == 0`); summative evaluations are excluded
- Current rubric: `rubric_id` / `rubric_version` 5, set once at the top
- Main outcome: **quality score (0–100)** =
  `100 * (coverage + avg_specificity + utility)` from `review_scores()`, i.e.
  weighted, rubric-normalized coverage (number of competencies detected),
  mean competency specificity (1–4) and utility. Sentiment is reported
  separately, not part of quality
- Competencies: per review, `competency_score` holds one row per detected
  competency with its specificity (1–4). Not detected = no row, so join with
  `rubric_competency` to keep competencies detected 0 times
- Completed reviews only: human `statusCode == 2`, AI `statusCode == 5`
  (`review_scores(error_on_incomplete = FALSE)` drops the rest)
- AI vs human reviewers: `reviewer.human` (0 = AI)

### Core faculty (`core-faculty.qmd`)

- Core faculty program start: hard-coded `core_start = 2025-01-01` for
  everyone (`evaluator.core_faculty_start` exists per person if starts become
  staggered)
- `evaluation.core_faculty` flags evaluations given *as* core faculty;
  **ever-core** = anyone who was core at some point, including their
  evaluations from before they became core
- One person can have several `evaluator` rows (e.g. after a title change);
  rows sharing `original_evaluator_id` are the same person, so use that as the
  person / random-effect ID. `acad_title` is per row, i.e. at the time of the
  evaluation
- Periods (before / after) and months are based on **rotation date**, not on
  when the evaluation was written
- Comparison groups: ever-core vs all other faculty. Descriptive charts also
  split out clinical fellows / post docs (`acad_title` `CLINICAL FELLOW`,
  `POST DOC`); the models don't (yet)
- Very few core faculty (single digits), so all inferential results are
  flagged as exploratory in the report

## Comparisons and statistics

### AI – human concordance (`ai-eval.qmd`)

- Based on the evaluations that **every** reviewer (AI + all humans) scored
- Agreement: pairwise ICC(2,1) (two-way random, absolute agreement, single
  rater, `irr::icc`). Δ = mean AI–human ICC − mean human–human ICC
- Testing: **non-inferiority first** (pre-specified margin 0.10, based on the
  Koo & Li reliability bands), then **superiority** only if non-inferior
  (fixed order, no multiplicity correction)
- 90% percentile **bootstrap CIs over evaluations** (two-sided 90% = one-sided
  α 0.05), one-sided bootstrap p-values `(k + 1) / (B + 1)`; fixed seed,
  bootstrap chunks are `cache: true` keyed on the database's modified time
- Agreement across quality levels: ICC isn't comparable within subgroups, so
  use disagreement in score points (mean |AI − human| vs |human − human|),
  margin 0.2 × between-evaluation SD (Cohen's small effect), within tertiles of
  the **human-only** mean quality, plus a slope of Δ on quality
- Competency detection: detection patterns per evaluation (any / all / AI /
  human / AI only / human only), with % of evaluations and mean specificity
- Some chunks output a ready-to-paste results sentence for the paper

### Core faculty impact (`core-faculty.qmd`)

- A plain before/after comparison isn't enough (core faculty started higher,
  and everyone may drift over time), so the main design is
  **difference-in-differences**: ever-core vs other faculty × before vs after
- Quality score: linear mixed model,
  `quality ~ group * period + (1 | original_evaluator_id)` with `lmerTest`
  (REML, Satterthwaite df, 95% Wald CIs). The `group × period` term is the
  program effect. The random intercept stops prolific evaluators from counting
  as many independent observations
- Robustness check: per-person change (mean after − mean before), ever-core vs
  other, Wilcoxon rank-sum with Hodges–Lehmann shift; each person counts once,
  so only people with evaluations in both periods
- Per competency: DiD term only, to keep tables small
  - detection: logistic mixed model (`lme4::glmer`), reported as an odds ratio
  - specificity (only reviews that detected it): linear mixed model, reported
    as a difference in points
  - Holm correction over all competency × measure tests
  - models that fail to fit show "–" rather than stopping the report
  - per-faculty change (after − before) for ever-core faculty only, as a strip
    plot plus counts of increases / decreases. Descriptive, no test: with ~5
    people in both periods a signed-rank test can't reach p < 0.05
- Utility: the raw AI utility score (`utility_score_value`, 1–4), treated as
  numeric like specificity; same charts, DiD model and per-faculty test as the
  quality score, plus stacked bars of the % of reviews per utility level by
  group × period. Not independent of quality (it's 20% of the score)
- Charts and tests shared by several outcomes are helper functions that take
  the outcome column (`plot_person_monthly()`, `plot_group_monthly()`,
  `group_period_table()`, `did_lmm()`, `person_change_wilcox()`), rather than
  copied chunks
- Factor levels are set so the reference is the natural baseline:
  `group = c("Other", "Ever-core")`, `period = c("Before", "After")`; the DiD
  coefficient is `groupEver-core:periodAfter`
- Known limitations and things to revisit with more data (random slopes,
  covariates, staggered starts, event study) are listed in the HTML comment at
  the top of the report

## Visualisation choices

- `ggplot2` with a shared `plot_theme` (`theme_minimal(base_size = 12)`, only
  horizontal gridlines, legend on top left, title aligned to the plot). Numeric
  x-axes get `numeric_x` (horizontal labels, vertical gridlines)
- Fixed colours with consistent meaning within a report: blue `#2a78d6` =
  core / ever-core / AI, orange `#eb6834` = non-core / other faculty. Other
  categories use different hues so a colour never changes meaning. Categorical
  palette (max 8, in this order): `#2a78d6`, `#eb6834`, `#1baf7a`, `#eda100`,
  `#e87ba4`, `#008300`, `#6250d6`, `#e34948`. Green `#1baf7a` = increase, red
  `#e34948` = decrease. Ordinal levels (e.g. utility 1–4) use a single
  sequential hue (purple shades, light = low)
- Before vs after: hollow points (shape 21, white fill) before, filled
  (shape 16) after; lighter alpha for bars before becoming core
- Time charts: monthly x-axis on a shared range (`month_range`) and a dashed
  vertical line at the program start (`core_start_line`)
- Show the n: totals above stacked bars, review counts next to monthly means,
  n in subtitles; note that months with few evaluations are noisy
- Long legends: smaller legend text, wrap over columns or rows, stack legends
  vertically (`legend_stack`); long axis labels wrapped with
  `scales::label_wrap()`. Footnote-style markers in legends (e.g. `*` = no
  evaluations before the program) are explained in the caption
- Prefer one chart per idea, with a simpler alternative (e.g. dumbbell chart)
  next to a denser one rather than overloading a single plot
- Tables: `knitr::kable()` with readable column names; estimates as
  `est (low to high)`, p-values with `format.pval(digits = 2, eps = 0.001)`
- British spelling in code and text (`colour`, `summarise`)

## Code conventions

- Output: HTML via Quarto, `echo: false`; libraries loaded in the first
  chunk with messages and warnings off
- Reusable functions, shared plot pieces and constants go in a hidden
  helpers chunk (`#| include: false`) at the top of the report. Small,
  data-specific objects (e.g. a colour map for one chart) stay next to the
  data they describe
- Data in `dplyr` on `tbl(conn, ...)`, `collect()` as late as practical; use
  `local()` for R values inside database filters
- Short comments explaining *why*, not *what*; method explanations for readers
  go in the markdown text above each analysis
- "Data last modified" date (from the database file) is shown in the report
- Don't render the report yourself; test queries and models in a scratch R
  script (e.g. `knitr::purl()` the report and `source()` it)

## Packages

- Data: `dplyr`, `tidyr`, `lubridate`, `glue`, `sqlife` (database helpers),
  `pkgload::load_all()` to use the package's own functions (e.g.
  `review_scores()`)
- Plots and tables: `ggplot2`, `scales`, `knitr` (`kable`), `htmltools`
- Statistics: `lme4`, `lmerTest` (mixed models), `irr` (ICC), base `stats`
  (`wilcox.test`, `p.adjust`)
