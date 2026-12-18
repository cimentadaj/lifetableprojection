# ODAP-2026 TODO

Scope source: **"TOR ODAP 2026 Consultant 14.09.2026.pdf"** (attached to the UN offer email of
29 Sep 2026), plus the action items from the Jorge / Patrick / Ivan call on 5 Oct 2026.
Only work named in the ToR is listed here. The old backlog in `TODO.md` is out of scope.

| Deliverable | Due | Shown by |
|---|---|---|
| **Task 1**: indirect mortality modules | **16 Dec 2026** | Running the three modules on published census and survey tables for a recent country, including in bulk at subnational level |
| **Task 2**: model life table modules + release | **9 Mar 2027** | Cloud and Docker deployment, outputs checked against Mortpak and the Division's R code, brief user docs |

Backend source for the new methods: **`IvanWilli/MortIndEst`** (cloned at `~/repositories/MortIndEst`).
Legacy model life tables: `IvanWilli/MortpakAbacusLegacyMLT`. Reference tables: `DemoToolsData::modelLTx1`.

---

## Definition of done (applies to every module task)

The ToR feature table (rows 1–6, 8, 11, 12, 14), mapped to this repo's module pattern (`module_plan.md`):

1. **Template + sample**: a worksheet-style CSV/Excel template and a sample file in `inst/extdata/`.
   Upload and download both work.
2. **Validation**: a module-specific validator returning the app's standard checks table
   (`check`, `message`, `pass` = "Pass"/"Fail"), one row per check per `.id`.
3. **Visualisation**: at least one plotly chart of the estimates, updating per group.
4. **Diagnostic feedback**: a plain-language summary of the result plus warnings
   (for example, an estimate falling outside the model life table range).
5. **Bulk**: grouped `.id` input runs per group, keeps `.id`, offers single-group vs all-groups
   download (`module_plan.md` Phase 3).
6. **Customisation**: the method parameters are exposed as controls, with sensible defaults.
7. **i18n**: every user-facing string goes through `i18n$t()` and has EN/FR/ES entries in `inst/extdata/translation.json`.
8. **Tests**: unit tests in `tests/testthat/` pass. The Chrome end-to-end run covers
   `module_plan.md` Testing Checklist Phases 1–5 (sample, upload, grouped download, language, navigation).

---

## Task list

| ID | Task | Depends on | ToR | Effort |
|---|---|---|---|---|
| T0 | Dev and test environment (R in Docker, testthat scaffold, Chrome e2e procedure) | none | (enabler) | S |
| T1 | Add MortIndEst + shared backend wrapper and error contract | T0 | Task 1 | S |
| **T2** | **Child mortality from children ever born / dead (Brass, `childmort_brass`)**: **FIRST** | T0, T1 | Task 1 | **M** |
| T3 | Adult mortality from orphanhood (`orphanhood_one`, `orphanhood_two`, HIV variants) | T1, T2 | Task 1 | L |
| T4 | Intercensal survival (`intercensal_survival`, methods + HIV/ART) | T1, T2 | Task 1 | L |
| T5 | FR/ES translations for T2–T4 | T2–T4 | row 14 | S |
| T6 | Task 1 acceptance demo: recent country, subnational bulk | T2–T5, data from Patrick | Task 1 output | M |
| T7 | Model life tables: empirical relational approach (Brass logit) | T0, T1 | Task 2 | M |
| T8 | Model life tables: classic systems (Coale-Demeny, UN) | T0; Sarah's code (Patrick) or `MortpakAbacusLegacyMLT` | Task 2 | M |
| T9 | Model life tables: HIV- and treatment-adjusted variants | T8 | Task 2 | M |
| T10 | Check outputs against Mortpak and Division R references | T2–T4, T7–T9 | Task 2 | M |
| T11 | Performance tuning + user testing with national counterparts | T6, T10 | Task 2 | M |
| T12 | Deployment: cloud + local Docker image with new modules | T2–T9 | row 13 | S |
| T13 | Brief user documentation for new modules | T2–T9 | row 9 | S |
| **T14** | **Local install for non-technical users: installers for Windows, macOS and Linux on top of the Docker image, built by GitHub Actions. ALWAYS PENDING UNTIL DONE** | T12 | row 13 | M |
| T15 | Model life tables, smaller additions: BESTFT as its own method; log-quad tables and e0 projections | T8 | Task 2 (extra) | S–M |
| T16 | Possible new module: base population for ages 0-9 (DemoTools `basepop_five` / `basepop_single`) | T0 | not in ToR (proposal) | M |
| T17 | New module: census adjustment protocol (`sarahertog/censusAdjust`), the pending project to move into ODAP | T16 | not in ToR; requested by the Division | L |

**Next developments (after the 16 Dec deliverable), in order:**
1. ToR modules left: T7 (relational model life tables, Brass logit) and T9 (HIV- and ART-adjusted model life
   tables).
2. Smaller additions: T15 (BESTFT; log-quad and e0 projections).
3. Delivery: T12 (a reproducible Docker image) and T14 (installers for Windows, macOS and Linux on top of it).
4. New modules beyond the ToR: T17 (the census adjustment protocol, censusAdjust, which the Division asked to bring
   into ODAP, with a Uganda test dataset) and T16 (base population, one of its steps, also usable on its own).
5. Alongside: T10 (MortPak or Division references for child mortality, orphanhood and intercensal survival) and
   T11 (user testing with national counterparts).

Critical path to 16 Dec: T0 → T1 → T2 → (T3 ∥ T4) → T5 → T6.

---

## T0: Dev and test environment

**Status: local R environment DONE (4 Nov 2026).** Installed natively instead of Docker:
- `rig` 0.11.1 → R 4.6.2 (`/opt/R/4.6.2`, repos = P3M binaries for Ubuntu 26.04 "resolute").
- System libraries via apt: the list printed by `pak::pkg_sysreqs()` (`libfreetype6-dev` is `libfreetype-dev` on 26.04).
- Packages: `PKG_SYSREQS=false Rscript -e 'pak::pak(c("deps::.", "IvanWilli/MortIndEst", "timriffe/DemoToolsData", "devtools", "testthat"))'`
  (253 packages, about 1.5 min). All 28 Imports + MortIndEst/DemoToolsData load; MortIndEst Panama example matches Manual X.
- Run from local source: `Rscript -e 'pkgload::load_all("."); shiny::runApp(run_app(), port = 8180, launch.browser = FALSE)'`.
  The landing page renders all 5 module cards in Chrome. A Shiny console error ("Error in inputBinding.receiveMessage()")
  was already showing on the landing page before any of this work.

Remaining for T0:
- ~~testthat scaffold~~: done with T2 (`test-childmort.R`, plus a fixture under `tests/testthat/fixtures/`); `devtools::test()` runs locally.
- Chrome e2e procedure: run the app on `http://localhost:8180`, follow `module_plan.md` Phases 1–5, and check
  download ZIPs by fetching the `session/<token>/download/<id>` link with curl rather than saving through the browser.
- Optional later: Docker dev image for CI or for others (the release `Dockerfile` installs from GitHub, not local source).

## T1: MortIndEst dependency + shared backend layer

**Status: DONE (4 Nov 2026)** on `dev/childmort-module`. `DESCRIPTION` changes landed with T2 (`89395b9`);
`run_by_group(data, fun, ..., check = NULL)` in `R/backend_indirect.R` (`582539a`) is now used by
`run_childmort()`. It returns one bound table per table `fun` returns, with `.id` first and `.id_label` attached,
plus `group_errors` (`.id`, `message`) for failed groups. Tests: `tests/testthat/test-backend_indirect.R`.
The error contract is unchanged until Ivan and Roy decide.

- `DESCRIPTION`: add `MortIndEst` (Imports) and `DemoToolsData` (Imports; `childmort_brass` needs it
  at runtime, although MortIndEst only lists it under Suggests). Add the `Remotes` entries for both.
- New `R/backend_indirect.R` with a generic `run_by_group(data, fun, ...)` that splits on `.id`,
  calls the MortIndEst function, binds the results back together with `.id`, and catches errors
  per group so one bad group doesn't kill the batch.
- Error contract: a per-group `status` / `message`. Align with whatever Ivan and Roy decide
  (Oct 5 action item: how validation and computation errors are returned to the app).
- Check: the backend wrappers stay in this app for now. Move them to ODAPbackend later if Tim wants them there.

## T2: Child mortality from children ever born / children dead (FIRST TASK)

**Status: DONE (4 Nov 2026) on branch `dev/childmort-module`** (commits `89395b9`, `307d394`, `90627f0`).
- Backend `R/backend_childmort.R`, module `R/mod_childmort.R`, landing card, navigation, 44 EN/FR/ES strings.
- Unit tests: `tests/testthat/test-childmort.R`. The full suite has 28 tests and 79 expectations, 0 failures, plus the 1 golem test that was already skipped.
  The Panama sample reproduces Manual X Table 53 to 4 decimals.
- Chrome e2e passed `module_plan.md` Phases 1–5: sample run (Trussell and Palloni-Heligman), 2-region CS upload with
  Region grouping, group switch, single and all-groups ZIP downloads (contents checked), FR/ES switch, back and
  re-entry navigation, invalid-file validation.
- Problems found in shared code during T2, **all fixed on 4 Nov 2026** (unit tests plus a Chrome check each):
  - Tab labels "Upload Instructions" / "Method Documentation" stayed in English after a language switch.
    Fixed for all five upload modules (`6dbdb23`, `tests/testthat/test-info-tab-labels.R`).
  - Clicking Confirm in the grouping modal without picking columns or ticking "No grouping" made
    `ODAPbackend:::create_groupid()` put each row in its own group. The modal now asks for a column or the tick;
    this also covers the life table page (`2be5bd9`, `tests/testthat/test-grouping-modal.R`).
  - Re-uploading the same file after Cancel didn't reopen the grouping modal. Fixed for the five upload
    modules (`df34c0d`) and the life table page (next commit).
- Found in the full Chrome re-test (4 Nov 2026) and fixed:
  - The grouping modal opened the column menu over the "No grouping" checkbox (Semantic UI autofocus), so a click
    on the checkbox picked a column (`c92b5de`).
  - "Browse...", "no file selected" and "Upload complete" stayed in English in every upload widget (`342e811`).
- Still open, not caused by this branch: the browser console logs `[shiny] Error in inputBinding.receiveMessage()`
  once per language switch (same on the code before these fixes).
- Follow-ups (4 Nov 2026): a "Results for: …" line above the chart, a warning when the controls no longer match the
  shown results, and a hint that the model life table sex only changes the implied e0 (`73be953`).

**v2 (24 Nov 2026), on branch `dev/childmort-v2`:** rebuilt on Ivan's updated `childmort_brass()` (MortIndEst `be1d88b`,
pinned in `DESCRIPTION` so later MortIndEst changes can't break the deployed app). Covers Patrick's 23 Nov requests:
- The five Mortpak QFIVE input types: counts with a `Women` column (two of CEB, CD, CS), or averages per woman
  (CEB with CS or CD, or CEB with `PropDead`).
- Date of observation as Year + Month (day 1, via `DemoTools::dec.date`), from the controls or from `Date` /
  `Year` + `Month` columns.
- Sex: both sexes (default), female or male.
- Mortpak-style results: 1q0, 4q1, 5q0 and e0 of the matching model life table for each estimate, with a chart
  selector for the indicator. An "All families" option shows every family of the multiplier variant.
- MAC is asked for with Palloni-Heligman only, the one variant whose `childmort_brass()` code uses `mam`.
- Three samples: Panama (Manual X), the Mortpak QFIVE template and Malawi 2008 (IUSSP).
- Unit tests: 36 child mortality tests, covering the three references, the five input types, the new validation
  checks, sex, dates and All families. Full suite: 107 tests, 581 expectations, 0 failures, plus the 1 golem test
  that was already skipped.
- Chrome e2e (24 Nov 2026), with every UI table compared to the backend to 4 decimals:
  - the three samples;
  - sex, Palloni-Heligman (Latin, MAC 30) and All families (28 rows);
  - uploads with PropDead, CEB+CD averages and CS+CD counts, plus Year/Month controls (a month change shifts dates by 0.5);
  - a two-country grouped upload with single and all-groups ZIPs;
  - validation messages (counts without Women, CEB ≠ CD+CS, PropDead as a percentage);
  - FR and ES.

  Fixed during that pass:
  - PropDead above 1 also raised "Children dead cannot exceed children ever born";
  - "Results for" said "Date column of your data" when the data had Year and Month columns.
- Sex ratio at birth (9 Dec 2026): MortIndEst added `srb` to `childmort_brass()` on 25 Nov (`2b7b814`, now
  pinned). The app asks for it whenever results include both sexes, with 1.05 as the default (as requested, the
  Mortpak QFIVE value; MortIndEst's default is 1.04). MortIndEst also changed how both sexes are built: the female
  and male tables are now interpolated separately and then combined, where before one both-sex table (combined at
  each level) was interpolated. Female and male results are unchanged; both-sex 1q0 moves by up to 5e-4 and comes closer to Mortpak
  QFIVE (Panama 1976: 1q0 within 7e-5 instead of 5e-4; 4q1 and 5q0 within 1.5e-4 with Trussell, 5e-4 with
  Palloni-Heligman). The ratio itself barely matters: 1.04 or 1.05 moves the results by less than 2e-5, so the
  earlier guess that the gap came from 1.04 against 1.05 was wrong.
- To report upstream: `childmort_brass()` at `2b7b814` still calls `aes()` without `ggplot2::`, and the NAMESPACE
  imports only `%>%`, so it fails with "could not find function "aes"" unless ggplot2 is attached. The app uses its
  own copy (`childmort_brass_fast()`), so only the tests call it, inside `with_mortindest_deps()`.

**Why first:** smallest backend (148 lines, one census, no HIV or two-census logic), and it has a
built-in check: the roxygen example must reproduce **UN Manual X Table 53 (Panama 1976)** to 4 decimal places.
The Oct 5 action items also assigned it to Jorge (child mortality module architecture, then an early result to Yvonne).

**Backend facts (`MortIndEst::childmort_brass`, read in full):**
- Args: `CEB, CD, W, age = seq(15,45,5), variant = "trussell" | "palloni_helligman",
  mlt_model, Sex = "male" | "female", date_obs, mam` (mean age at maternity, used by Palloni-Helligman only; defaults to 27).
- Returns a list:
  - `qx_estimate`: `age, lx, qx, x, t, date_t` (x = 1,2,3,5,10,15,20 hard-coded).
  - `mlts_interp`: `age, sex, x, lx, date_t, age_mlt, mx_mlt, qx_mlt, lx_mlt, ex_mlt`.
- **Requires exactly 7 rows, ages 15–45 by 5.** Anything else silently misaligns `x`.
- No input checks: CD > CEB, W = 0, or NA give silent garbage or Inf.
- Model families: Trussell uses `North/South/East/West`; Palloni-Helligman uses
  `Latin/Chilean/South_Asian/Far_East_Asian/General`. Mismatches silently fall back to West or General.
  Verified: these names match `DemoToolsData::modelLTx1$family`, whose `sex` values are `male` and `female`.
- Defaults are announced with `message()`. The wrapper always passes explicit values.

**Template / sample**
- Columns: `Age` (15,20,…,45), `Women`, `CEB`, `CD` (or `CS` = children surviving; the wrapper derives
  `CD = CEB − CS`), optional `Date` (per-group date of observation, overriding the UI value), plus any grouping columns.
- Sample: Panama (Manual X Table 49) saved as `inst/extdata/childmort_sample.csv`. Also a 2-group sample (Panama ×2 regions) for bulk.

**Controls:** variant (radio); model family (choices change with the variant); MLT sex
(male/female); date of observation (numeric, decimal year); mean age at maternity (shown only for Palloni-Helligman).

**Outputs**
- Table: age group of women, `x`, `qx`, `t`, `date_t`, implied e0 level.
- Chart: q(x) estimates vs reference date (`date_t`), one series per group, x-labels `q(1)…q(20)`.
- Diagnostics: flag age groups 15–19 and 45–49 as less reliable (Manual X guidance), and flag any `lx` outside the MLT range.
- Download: CSV of both data frames + PNG of the chart. All-groups ZIP for bulk.

**Files** (per `module_plan.md`)
- New: `R/mod_childmort.R` (built on `mod_simple_module_server`; `mod_odap.R` is the nearest analogue,
  with its own sample loader and validator), `R/backend_childmort.R` (validator + wrapper),
  `inst/extdata/childmort_sample.csv`, `tests/testthat/test-childmort.R`.
- Edit: `R/app_modules.R` (registry entry), `R/app_handles.R` (navigation), `R/app_ui.R` + `R/app_server.R`
  (landing card), `inst/extdata/translation.json`, `DESCRIPTION`.

**Unit tests (`test-childmort.R`)**
1. Panama sample → wrapper reproduces Manual X Table 53 `qx` to 4 dp:
   `0.0952, 0.0580, 0.0707, 0.0757, 0.1021, 0.1201, 0.1308`.
2. `CS` input gives the same result as the equivalent `CD` input.
3. Validator fails on: missing column; ages ≠ 15..45 by 5 or ≠ 7 rows; `CD > CEB`; `Women <= 0`; `CEB < 0`; NA values.
   Each failure returns a readable `message`.
4. Variant/family mismatch is rejected (no silent fallback).
5. Palloni-Helligman runs with `mam` and returns 7 finite `qx`.
6. Grouped input (2 `.id`s) returns 7 rows per group with `.id` kept. One broken group returns an
   error status for that group only; the other group still computes.
7. The per-group `Date` column overrides the UI date in `date_t`.

**Chrome e2e** (`module_plan.md` Phases 1–5): landing card → module → sample → validation passes →
run → table + chart render → change variant/family → re-run → upload the 2-group CSV → switch groups →
download current group and all groups → switch to FR and ES → go back and re-enter (state resets).

**Done when:** all unit tests pass in the T0 image, the Chrome run passes all five phases, and the
Panama numbers in the UI match Manual X.

## T3: Adult mortality from orphanhood

- `orphanhood_one` (single census or survey: proportion with mother/father alive by respondent age,
  mean age at childbearing, maternal/paternal) and `orphanhood_two` (two observations; variants
  `timaeus` (default), `preston_chen`, `masquellier_timaeus`).
- Brass logit smoothing (`brass_logit`, `brass_logit_e0`, `brass_logit_5q0`); model family or user standard `lx`.
- HIV sub-item: antenatal prevalence, vertical transmission, fertility ratio, male prevalence and partner inputs, as an
  "advanced" panel.
- Built-in checks: roxygen examples for Iraq 1997 (published 45q15) and Kenya 1999 AIDS-adjusted.
- Output: `adult_mort_index` (q15_45 by respondent age with date). Chart: 45q15 vs reference date.

**Status: DONE (9 Nov 2026)** on branch `dev/orphanhood-module`, which starts from `dev/childmort-module` because it
needs the T1 layer. Commits: `d95005c` (backend), `806214c` (module), `4a9f7fb` (fixes from the Chrome run),
`fb9321b`, `78ee128`, `24d0652` (Masquelier-Timaeus), `35578f6` (Spectrum). Not pushed.

- Backend `R/backend_orphanhood.R`, module `R/mod_orphanhood.R`, landing card, navigation, 112 EN/FR/ES strings.
- **Template** (one row per five-year age group of respondents):
  - One census or survey: `Age`, `NotOrphaned` (proportion with the parent alive).
  - Two censuses or surveys: `NotOrphaned1` and `NotOrphaned2` instead. The module detects this from `NotOrphaned2`.
  - Optional columns:
    - `Date`, or `Date1` and `Date2`: decimal years.
    - `MAC`, or `MAC1` and `MAC2`: mean age at childbearing, one value or one per age group.
    - `HIVPrev`: one census only.
  - Each optional column overrides its control, per group.
  - It's a wide format because the grouping check (`ODAPbackend:::check_groupid`) needs `Age` to be unique within
    each group, so a long format with two rows per age would fail grouped uploads.
- **Methods:**
  - One census: `orphanhood_one`.
  - Two censuses: `orphanhood_two` with all three variants, Timaeus (default), Preston-Chen and Masquelier-Timaeus.
- **Brass logit standard:**
  - A model life table: 9 families, level by e0 or by 5q0 (the level with the closest 5q0), female tables for mothers
    and male tables for fathers.
  - Or a custom `lx` for ages 15–85, typed or pasted into a table.
  - Or the Spectrum HIV model life tables: HIV prevalence, ART coverage and 5q0; this covers `brass_logit_5q0`.
  - The wrapper builds the model standard and passes it as `mlt_data_input` with `brass_logit = TRUE`. This works
    around MortIndEst bug 1 below.
- **HIV, both MortIndEst options:**
  - Timaeus and Nunn: one census, `HIVPrev` column (antenatal prevalence for mothers, male prevalence for fathers),
    vertical transmission (default 1/3), fertility ratio, and the proportion of men with an infected partner.
  - Spectrum life tables: one census, or two censuses with Timaeus or Preston-Chen.
  - Masquelier-Timaeus: HIV prevalence, ART and PMTCT series by calendar year, typed or pasted into a table (blank
    cells allowed), plus the period-covariates option (midpoint or average).
    - The same series is used for every group; per-group series would need another input.
- **Samples** (picked next to the sample button):
  - Iraq 1997 (IUSSP).
  - Panama 1977–1980 (Preston-Chen example).
  - Kenya 1999 with `HIVPrev` (IUSSP AIDS).
  - South Africa 2007–2016, whose HIV series fills the table.
- **Not exposed:** interpolation between model life table levels (`brass_logit = FALSE`). For mothers it would use the
  male tables (bug 1 below), and there is no workaround from outside MortIndEst.
- **MortIndEst issues to report to Ivan:**
  1. `orphanhood_one()` and `orphanhood_two_timaeus()` filter `MortCast::MLTlookup` with
     `sex == ifelse(sex == "f", 2, 1)`. Inside `filter()`, `sex` is the column, so this always selects the **male**
     tables, also for maternal orphanhood. Preston-Chen goes through `orphanhood_one()`, so it is affected too;
     Masquelier-Timaeus hard-codes `sex == 2` and is fine.
     - Size: up to 0.019 in 45q15 (Iraq, CD West, e0 60).
     - Fix: compute the sex code before the pipe and use `sex == !!code`.
     - `test-orphanhood.R` pins the current upstream behaviour, so that test fails once this is fixed.
  2. The orphanhood code calls dplyr, purrr and tidyr functions without importing them; NAMESPACE imports only `%>%`.
     Without dplyr attached, `lag()` silently becomes `stats::lag()` and Preston-Chen gives wrong proportions.
     - The app wraps each call in `with_mortindest_deps()`, which attaches those packages for the duration of the
       call.
     - Checked from an installed build in a clean R session.
     - `childmort_brass()` is not affected.
  3. `orphanhood_one(mac = NULL)` fails with "arguments imply differing number of rows". The app requires a MAC.
  4. The Spectrum path calls `rms::rcs()` and DemoTools functions without importing them, and reads `mods.r` (lazy
     package data) without `MortIndEst::`, so it only works with rms, DemoTools and MortIndEst attached.
     - `with_mortindest_deps(extra = ORPHANHOOD_SPECTRUM_PACKAGES)` attaches them for the call and detaches everything
       it added.
- **Unit tests:** `tests/testthat/test-orphanhood.R`, 42 tests and 302 expectations.
  - Iraq 1997 reproduces the published IUSSP 45q15 within 0.0007.
  - Kenya 1999 with HIV is within 0.3%.
  - South Africa Masquelier-Timaeus p25 matches the workbook within 0.001.
  - The Spectrum results equal the direct MortIndEst call.
  - The Salomons paternal two-census example is kept as a snapshot.
  - Also covered: validation (including proportions that rise with age, i.e. the proportion orphaned entered by
    mistake), HIV series checks, grouped runs with a failing group, column overrides, settings and diagnostics, and
    translation coverage.
  - Full suite: 90 tests, 460 expectations, 0 failures, 1 golem skip.
- **Chrome e2e (9 Nov 2026):**
  - All four samples.
  - Typed into the custom table, the IUSSP standards reproduce the published values in the UI: Iraq exactly, and
    Kenya with HIV within 0.3%.
  - Timaeus and Preston-Chen; paternal with HIV.
  - Masquelier-Timaeus:
    - South Africa with the pre-filled series matches the backend.
    - Editing the series or the period option shows the out-of-date warning.
    - Mother-only rule; empty series; HIV files in the ZIPs.
    - Two provinces with the series typed in, plus an all-groups ZIP.
  - 5q0 level.
  - Spectrum for one census (Kenya) and two censuses (Timaeus, Preston-Chen), with the Masquelier-Timaeus combination
    refused.
  - FR and ES for the new controls.
  - Two-region one-census upload grouped by Region: group switch, plus single and all-groups ZIPs with contents
    checked.
  - Two-province two-census upload with dates and MAC from the controls, including a group that fails Timaeus: the
    error is shown in the chart and `orphanhood_errors.csv` is in the ZIP.
  - FR and ES across both steps and the docs; back and re-entry navigation.
  - Invalid files: percentages, proportion orphaned, missing column.
  - No new console errors; only the known `inputBinding.receiveMessage()` error on a language switch.
- **Found in shared code, not caused by T3, left as is:**
  - After a language switch, the group selector goes back to the first group (confirmed in child mortality too).
  - In all six upload modules, `shinyjs::show/hide(id = ns(...))` inside module observers namespaces the id twice,
    so those calls do nothing.
    - Users don't hit it today: the Previous button hides the results with jQuery, and uploads happen on the upload
      step.
    - Orphanhood now hides the download button itself when a run fails.

**Update (10 Dec 2026), after the Division's answers:**
- Proportions from counts are alive / (alive + not alive), so respondents whose parent's survival is not known are
  already left out. That is how the Division computes them. The Upload Instructions now say so.
- Estimates from respondents under 15 are less robust (proxy answers, adoption and fostering). The docs, the
  diagnostic note and the ZIP note now say to prefer the estimates from ages 15 and over. Within one census the
  proportion with a living parent should fall steadily with age; differences between censuses reflect the quality
  of each census.

## T4: Intercensal survival

**Status: built and tested (24 Nov 2026) on branch `dev/intercensal-module`**, on MortIndEst `be1d88b`
(`intercensal_survival()` has not changed since). Not pushed or deployed yet.

**Module**
- Backend `R/backend_intercensal.R`, module `R/mod_intercensal.R`, landing card and navigation.
- Samples: Panama females 1960–70 (UN Manual X) and Japan females 1960–70 (Feeney 2002).
- Strings: about 100 EN/FR/ES.
- Input: Age (5-year groups from 0, last one open), Pop1, Pop2. Optional: Date1/Date2 (text dates or decimal
  years) and Sex (per group).

**Controls**
- Method: the six methods (survival ratios, back and forward projection, variable-r, Feeney, Preston logit).
- Family: 9 MortCast families or All families.
- Sex; census dates as year/month/day; ages used for the fit; accepted e0 range.
- Reference e0 for Feeney and logit. By default it is each family's survival-ratio level; MortIndEst crashes
  without one.
- Optional 1q0/5q0.
- Spectrum HIV life tables (prevalence and ART as proportions; the wrapper passes percentages, see below).

**Outputs**
- Summary per family: e0 of the fitted life table, 45q15, 35q15, the median and mean implied level,
  interquartile range, coefficient of variation, ages used and reference e0.
- Chart of the implied e0 by age (filled points = ages used, dashed line = selected level).
- By-age table: populations, survival ratio, implied e0, used for the fit.
- Diagnostics:
  - survival ratios above 1;
  - first census moved to make the interval a multiple of 5;
  - high coefficient of variation;
  - levels clamped to the accepted range;
  - Feeney variable-r variant;
  - logit e5 limit;
  - families that failed.
- ZIP: summary, by age, fitted life tables, chart and info file; all-groups ZIP.

**Validation**
- Five-year ages from 0, each once (catches two sexes in one file that is not grouped by Sex); populations above 0.
- Date1 and Date2 both or neither, readable, 2.5–30 years apart; Sex female/male, one value per group.

**Checks**
- UN Manual X, Panama:
  - variable-r, ages 10–30: mean 60.06 (Manual 60.3);
  - survival ratios without ages 10, 20, 35, 55 and 65: mean 58.2 (Manual level 16.1, e0 57.75).
- Synthetic stable populations from CD West female e0 = 60:
  - survival ratios recover 60.0; variable-r and Feeney within 0.5;
  - with no growth, forward and back projection also give 60.0;
  - with 2% growth they come out about 1.9 and 3.5 higher (see the issues below).
- Synthetic Spectrum HIV population: the HIV option recovers e0 and 45q15 exactly.
  - This test checks the wiring; the evidence on units is in the HIV issue below.
  - HIV works with survival ratios, the projections, variable-r and Feeney, and with males.
  - The app refuses Preston logit with HIV (see the issues below).
- Japan Feeney example (snapshot): 72.7.

**Tests**
- Unit tests: `tests/testthat/test-intercensal.R` (23 tests; full suite 130 tests, 816 expectations, 0 failures, plus the 1 golem test that was already skipped).
- Chrome e2e, with every UI table compared to the backend:
  - both samples and all six methods;
  - reference e0 (default and typed); All families (9 rows); the Manual X age selection; dates typed in the
    controls;
  - synthetic HIV upload; HIV without 1q0/5q0 and HIV with logit (errors shown);
  - male via the Sex control; e0 range 50-60 (clamped note; out-of-range error); 30 February (invalid date);
  - installed package in a clean R session; browser console (only the known language-switch error);
  - two sexes grouped by Sex, with single and all-groups ZIPs;
  - invalid files (two sexes not grouped, Date1 only);
  - FR and ES (switched live on results); navigation between modules.

**MortIndEst issues to report to Ivan (intercensal_survival)**
- `span_pre_smooth` always fails: `object 'plot_smooth_nSx' not found` (line 481). The app does not offer
  pre-smoothing.
- `mlt_input_data` refers to `mlt_data_input`, which does not exist. The app does not offer custom tables.
- Feeney and logit crash when `mlt_e0_logit_feeney` is `NULL` (`round(NULL / 2.5) * 2.5` is `numeric(0)`, not
  `NULL`). The app passes the survival-ratio level.
- In the logit method, the e5 limit `min(max(e5_hat, range[2]), range[2])` always returns the upper limit.
- Question for Ivan: on stable populations growing at 2%, forward and back projection give e0 1.9 and 3.5 years
  above the true 60. Survival ratios are exact, and so are both projections with no growth.
  - The projections compare populations cumulated from the open group with stationary survival ratios, so this
    may be expected under growth, or an artefact of how the test populations were built.
- Preston logit with the Spectrum HIV tables always fails: the logit branch passes "HIVSpectrum" to
  `intercensal_surv_Preston_logit_var_r()`, whose `match.arg` only accepts the nine families. The app refuses this
  combination with a message.
- A reference level outside the tables (e.g. 150 or 10) fails inside `purrr::accumulate`. The app accepts 20-100
  and rounds to 2.5 years, the grid MortIndEst uses, so the summary shows the level actually used.
- **HIV units:** `predictNQX()` (the Spectrum SVD-comp models) was fitted on percentages.
  - Its prevalence knots go up to 12.8 and its ART knots up to 90.5.
  - But `intercensal_survival()`, `orphanhood_one()` and the Masquelier-Timaeus code pass prevalence and ART as
    proportions; the orphanhood docs even say "must be proportions".
  - With 0.05 for 5%, the life tables barely change: e0 51.62 against 51.64 with no HIV, and 49.57 with 5 (for
    5q0 0.08, ART 0.1 or 10).
  - The intercensal wrapper multiplies by 100. **The deployed orphanhood "Spectrum life tables" option passes
    proportions, so it shows almost no HIV effect.** Not changed yet: to fix in MortIndEst or in both wrappers
    once Ivan confirms.
- `predictNQX(cm = 0.08, am = 0.4, ...)` returns a table whose 5q0 is 0.155, so `cm` is not reproduced when `am`
  is given.
- It calls dplyr, purrr, tidyr, ggplot2 (`aes` in logit) and, for HIV, rms / DemoTools functions without
  importing them. The app attaches them around each call.

**Open:** Ivan's comparison of Sara's interpolation (Oct 5 action item).

**Update (10 Dec 2026): ages in real census files.**
- Ages 0 and 1-4 given apart (0, 1, 5, 10, ...) are added into 0-4.
- From age 75, age groups with no population in either census are added into one open age group, with a note
  ("Ages 85 and over were added into one open age group ..."). A zero below 75 is still a validation error.
- Tested on the Division's IPUMS district file (1991-2002 and 2002-2014, common district geography), uploaded as
  is and grouped by district, period and sex: 584 groups, 3 refused at validation (zero population below 75),
  504 estimated, 77 failing in the estimation (21 with every survival ratio above 1, 56 with the level outside the
  e0 range). `tests/testthat/test-intercensal-uganda.R` runs it when `ODAP_UGANDA_DATA` is set.
- The all-groups ZIP for those 504 groups takes about 90 s locally (194 s on the server) and is 77 MB (one 300 dpi
  plot per group). It now shows a progress bar (see T11).
- Validation of that file took 28 s locally and 82 s on the server, with no feedback: every row's census dates
  were read again. Each distinct date is now read once (`intercensal_parse_date()`): validation takes about 1 s
  and the run about 35 s locally.

## T5: Translations
FR/ES for every string added in T2–T4, reviewed in the UI in both languages.
T2, T3 and T4 are done (T3: 112 strings, checked in the UI in FR and ES on 9 Nov 2026; T4: about 100 strings,
including its validation messages, errors and diagnostic notes, checked in the UI on 24 Nov 2026).
On 9 Nov 2026 the messages the two modules build while the app runs were translated too:
- validation messages, check names, the pass/fail column and the table controls;
- per-group error messages;
- chart hover text;
- model life table family names.

How: messages that carry values (column names) are translated through `%s` templates (`translate_messages()`), and
`render_translated_validation()` replaces the shared validation outputs for these two modules. Tested in
`tests/testthat/test-message-translation.R` and checked in Chrome.

Still English by design: the downloaded files (CSV headers, `analysis_info.txt`), data column names, and the rare
error messages that come from inside MortIndEst.
Shared, not changed: the other upload modules still show validation failures in English, because
`displayValidationResults()` looks up the Title-Cased message, which is never a dictionary key.

## T6: Task 1 acceptance demo
Ask Patrick for the target country and its published census and survey tables. Build a subnational bulk dataset for each of
T2–T4, run it in the deployed app, and record a GIF and a short write-up. This is the 16 Dec deliverable.

**Status (10 Dec 2026):** Uganda. Child mortality, orphanhood and model life tables were run on the deployed app
(8 Dec). The intercensal input arrived 9 Dec and runs locally (to deploy). Its national levels are not plausible,
most likely because of how the census samples were tabulated; to ask the Division for weighted counts. The results
and data findings are kept outside the repo (the data is not public).

## T7–T9: Model life tables (Task 2)
- T7: empirical relational (Brass logit with a user-supplied standard), fitted to user data. Outputs a full life table.
- T8: classic systems: Coale-Demeny (N/S/E/W) and UN (Latin, Chilean, South Asian, Far East Asian, General)
  by e0 or a child/adult mortality index. Sara's code is `sarahertog/MortpakAbacusLegacyMLT` (Patrick sent the link
  on 9 Nov 2026).

**T8 status (24 Nov 2026): MATCH and COMBIN built and tested on branch `dev/mlt-module`. Not pushed or deployed.**

**Code**
- Sara's repo is not an R package and has no licence file. With Jorge's OK, the three functions used are copied into
  `R/vendor_mortpak_mlt.R`, with attribution and commit `7f23b71`: MATCH, COMBIN and BESTFT, single-age versions.
  Only their roxygen headers are changed, into plain comments. Tell Sara and Patrick in the next email.
- Wrapper: `R/backend_mlt.R`. `mlt_table()` builds one table; `run_mlt()` builds one table per input row.
- Inputs:
  - MATCH: e0, 1q0, 5q0, 45q15 or 35q15;
  - COMBIN: 1q0 and/or 5q0 with 45q15 or 35q15;
  - the 9 MortCast families, female or male, open age 85–130.
- Outputs: the single-age table (MortCast `MLT1Ylookup`), the abridged one derived with
  `DemoTools::lt_single2abridged()`, and the indicators achieved.
- Checks: values outside a family's range are refused with the range; so are both sexes and inconsistent COMBIN
  inputs.
- `MortCast (>= 2.8.0)` in DESCRIPTION.

**Module**
- `R/mod_mlt.R`. No file upload (Jorge's call): the tables to build are typed or pasted into an editable table, as in
  demographydash. One row per table (Name, Sex dropdown, values); right-click to add or remove rows.
- Results:
  - summary of the values asked for and those achieved;
  - chart of m(x) or q(x) on a log scale, or l(x);
  - single-age or abridged table per row;
  - a message listing rows that could not be built;
  - ZIP download.
- About 50 EN/FR/ES strings.

**Tests**
- `tests/testthat/test-mlt.R` (19 tests), including low mortality (e0 80-85, 5q0 0.004, 1q0 0.003, 45q15 0.05),
  open ages 85, 100 and 130, and decimal commas.
- Self-consistency checks:
  - MATCH on a level's own 5q0 returns that level's m(x) exactly;
  - MATCH via e0, 5q0 and 45q15 agree within 0.15 of e0;
  - COMBIN fed a MATCH table's values rebuilds it within 0.05 of e0;
  - every indicator is reached within 0.001 (0.1 for e0);
  - COMBIN 5q0 is within 0.0005.
- Since 10 Dec 2026 (`e89f120`) the tables keep the values given, as Mortpak does: MATCH solves the interpolation
  weight so the table's indicator equals the value (e0 within 1e-6, probabilities within 1e-9), and COMBIN
  calibrates ages 1-4 and 15-79 after the graduation so 1q0, 5q0 and the adult indicator are kept. The Mortpak
  comparison is in T10.
- Chrome e2e:
  - MATCH, COMBIN, indicator change (names and sexes kept, values reset);
  - row added with the right-click menu; an out-of-range row is reported;
  - table and age selectors; chart measures; open age 100; ZIP contents;
  - FR and ES, including the sex dropdown read back in Spanish;
  - typing across a row with Tab;
  - pasting more rows than the table has, with a decimal comma;
  - removing a row; COMBIN with 5q0 blank; every row invalid;
  - every UI table checked against the backend;
  - no new console errors;
  - installed package in a clean session.
- Fixed during the checks:
  - the table jumped in width on the first click, so cells moved under the pointer (fixed column widths now);
  - a stray `errors` element made every run look failed (`result$error` partial match);
  - open ages that are not a multiple of 5 gave a single-age table longer than the abridged one (now refused);
  - decimal commas (0,05) from French or Spanish spreadsheets are now read.

**Not in this version**
- BESTFT as its own method (needs observed qx by age).
- HIV tables (T9).
- Log-quad and MortCast e0 projections.
- Brass relational (T7).

**Issues in Sara's code, worked around here**
- `lt_model_cdun_combin()` (abridged) calls `lt_model_un_bestft(sex = ...)`, but the argument is `Sex`, so it always
  fails.
- `lt_model_un_bestft(lt_compute = TRUE)` fails with the current DemoTools (`all(extrapFit %in% Age)`). COMBIN only
  uses `lt_compute = FALSE`.
- MATCH extrapolates without warning above the highest level and fails below the lowest. The wrapper checks the
  range first.
- The single-age functions take `Sex` "m" or "f" only. The documented "b" gives an empty lookup.
- The abridged MATCH calls `require(MortCast)`, which changes the search path. The app does not use it.
- T9: HIV- and treatment-adjusted variants (inputs: prevalence, ART coverage). Depends on T8.

## T10: Checks against reference implementations
For each module, a test fixture comparing outputs against Mortpak and the Division's R results, with
documented tolerances. Ivan noted that outputs differ across implementations (OrphaCook I vs II,
intercensal survival). Record which one is the reference. Ivan will supply cases where the methods break,
for stress tests (Oct 5 action item).

**Child mortality status (4 Nov 2026):** the only reference so far is UN Manual X Table 53 (Panama 1976,
Trussell / West), reproduced to 4 decimals in `test-childmort.R`. That is not a Mortpak comparison:
we have no Mortpak (CEBCD) or Division R outputs yet, and no Palloni-Heligman reference values.
Needed from Ivan / Patrick: Mortpak outputs for a few CEB/CD datasets, including at least one Palloni-Heligman case.

**Child mortality update (24 Nov 2026):** two more references come from Ivan's `childmort_brass()` examples, both in `test-childmort.R`:
- Mortpak QFIVE template (Palloni-Heligman, Latin, MAC 26, averages per woman, both sexes): 1q0 within 0.0005 and
  reference dates within 0.1 of the Mortpak output.
- IUSSP Malawi 2008 (Trussell, North): reference dates within 0.02. 1q0 is within 0.015, because IUSSP adjusts the
  logit intercept instead of interpolating between model life table levels (documented in MortIndEst).

Manual X Table 53 is still reproduced exactly.

**Orphanhood status (9 Nov 2026):** the references so far are the IUSSP spreadsheet values for Iraq 1997 (one census)
and Kenya 1999 (HIV), both reproduced in `test-orphanhood.R`.
- Masquelier-Timaeus: the South Africa p25 values match the workbook figures quoted in MortIndEst.
- There are no published values for the Timaeus and Preston-Chen two-census variants, or for the Spectrum life tables;
  the Salomons and Panama examples are snapshots only.
- Mortpak outputs are still needed for one and two censuses (maternal and paternal), plus Preston-Chen and Timaeus
  two-census reference values.
- MortIndEst's built-in family lookup uses male tables for mothers (see T3), so any comparison must use the app's
  wrapper or pass the standard explicitly.

**Model life tables status (10 Dec 2026):** checked against Mortpak, with the MATCH and COMBIN outputs the Division
sent (WPP 2024, year 2015): 12 MATCH tables (Coale-Demeny West, 6 male by e0 from 60.6 to 82.8, 6 female by 45q15
from 0.009 to 0.105) and 2 COMBIN tables (Coale-Demeny North male, West female).
Fixture `tests/testthat/fixtures/mortpak_mlt_reference.csv`, test in `test-mlt.R`.
- MATCH: matched value within 1e-4, other probabilities within 2e-4, e0 and e(x) within 0.06, q(x) within 1.5%.
- COMBIN: inputs kept within 1e-8, e0 and e(x) within 0.02, q(x) within 1%.
- The remaining q(x) differences come from the model tables, the closing of the table and BESTFT, not from the app.

## T11: Performance + user testing
Profile bulk runs with many groups (parallel downloads already exist). Run a session with selected national counterparts
and fix what they find.

**Progress feedback (10 Dec 2026):**
- Every all-groups download shows a progress bar with its stage (estimating the groups, writing the tables,
  drawing the charts, compressing the files) and the count of groups done: heaping, smoothing, graduation,
  old-age redistribution, model life tables, child mortality, orphanhood, intercensal survival. The life table
  module and grouped runs ("Estimating the groups, n of N") already had one.
- Shiny's progress bar and notifications are styled for this Semantic UI app (`inst/app/www/odap_feedback.css`):
  a card at the top centre of the window with a visible bar. Without it they were a small grey box over the footer.
- The data check results are a Semantic UI message (passed, some groups skipped, or failed) with the failed
  checks as a list and the groups under each one, and the table shows Pass/Fail as coloured labels.
- Every all-groups download was run in the browser with grouped files (12 to 584 groups): the bar moves and the
  ZIP holds one chart per group. That found a bug: the on-screen old-age redistribution ran
  `ODAPbackend::odap_opag()` on every group at once, which fails with two or more groups and an nLx column
  (`rescaleAgeGroups()`: `sum(AgeInt1) == sum(AgeInt2)` is not TRUE). It now runs the selected group
  (`0582b23`). Upstream: `odap_opag()` with several groups and nLx.

## T12: Deployment
Update the release `Dockerfile` (it installs from GitHub, so MortIndEst and DemoToolsData must resolve) and
the cloud deploy. Smoke-test every new module on both.

**Status (4 Nov 2026):** not started. The Docker image installs from GitHub master, so it needs
`dev/childmort-module` pushed and merged first. Done meanwhile: `R CMD build` + `R CMD INSTALL` into a
temporary library works; the installed package loads, reproduces Manual X and builds `run_app()`.

## T13: User documentation
A short page per module: inputs, template, parameters, how to read the outputs, references (Manual X etc.),
in the app's existing docs/info-button pattern.

**Child mortality: DONE (4 Nov 2026)** (`5728ad9`). The Method Documentation tab covers the method, both variants,
how to read the chart and the implied e0, the less reliable age groups, and references (Manual X, Brass 1968,
Trussell 1975, Palloni-Heligman 1985). Inputs and the template are in the Upload Instructions tab. EN/FR/ES.

**Orphanhood: DONE (9 Nov 2026)** (`806214c`). The Method Documentation tab covers:
- the method;
- one and two censuses;
- the standard life table;
- the HIV adjustment;
- how to read the chart, the adoption effect, and paternal reliability;
- references: IUSSP Tools 2013, Timaeus 1991 and 1992, Preston-Chen 1984, Timaeus-Nunn 1997.

The Upload Instructions tab lists both templates and the optional columns. EN/FR/ES.

## T14: Local install for non-technical users (Windows, macOS and Linux installers on top of Docker)

**Status (18 Dec 2026): not started. Keep this on the list until it is done.**

**Goal.** A demographer at a national statistics office, on Windows, macOS or Linux, downloads one installer for
their system, double-clicks it, and gets an "ODAP" shortcut that opens the app in the browser, running on their own
computer. No R, no terminal, no server. This is the "local" half of ToR row 13 (cloud + local).

**Approach: build everything in GitHub Actions, on top of the Docker image.**
1. **Docker image, built in CI.** On every version tag (`v1.2.0`), a workflow builds the image and publishes it to
   the GitHub Container Registry. Fix the current `Dockerfile` first:
   - pin the base image (`rocker/shiny:<version>`, not `latest`);
   - install the package from the repository checkout at that tag, not from GitHub master, so a release is
     reproducible;
   - include the WPP data the old-age redistribution needs (`wpp2024`, about 190 MB);
   - smoke-test the container in CI (start it, request the page, run one module);
   - build it for both `amd64` and `arm64` (Apple Silicon Macs, ARM laptops). Check that the base image has an
     `arm64` version; if not, start from `rocker/r-ver` and add Shiny, since running `amd64` under emulation is slow.
2. **One installer per system, built in a matrix job** (one runner per system, in parallel):

   | System | Runner | Installer | Shortcut |
   |---|---|---|---|
   | Windows | `windows-2025` | `.exe` (for example Inno Setup) | desktop and Start menu |
   | macOS | `macos-latest` (Apple Silicon; add an Intel build if needed) | `.dmg` with an `ODAP.app` | Applications and Dock |
   | Linux | `ubuntu-latest` | `.deb` and an AppImage (or a plain install script) | applications menu |

   The installers differ but share one launcher (kept small, ideally one script or one tiny program built for each
   system) that:
   - checks that Docker is installed and running, and says in plain words what to do if not;
   - pulls the image the first time (and offers updates later);
   - starts the container on `127.0.0.1` only, so the app is not exposed to the network;
   - opens the browser at the app and stops the container when the user closes the launcher.
   An offline variant ships the image inside the installer (`docker save`), for offices with poor internet; it
   will be large (likely over 1 GB), so check the size.
3. **Release on tag.** A release workflow attaches every installer to one GitHub Release, which is the download page
   for users. Signing, so the systems do not warn or block:
   - Windows: unsigned installers trigger SmartScreen ("More info → Run anyway"); Azure Artifact Signing or an OV
     certificate removes it over time.
   - macOS: Gatekeeper blocks unsigned apps downloaded from the internet. The app needs an Apple Developer ID
     signature and notarization (Apple Developer Program, yearly fee), done in the macOS job.
   - Linux: no signing needed for a `.deb` or AppImage installed by hand.
   Decide who pays for and holds the certificates.
4. **Test** on a clean computer or VM of each system without any development tools, then with one or two real users
   (with T11).

**To check before building.**
- **Docker Desktop (Windows and macOS) needs admin rights (and WSL2 on Windows), and a paid licence for large
  organisations and (probably) government bodies.** National statistics offices and the UN may not be able to
  install it. Check the current Docker terms; free alternatives are Rancher Desktop and Podman Desktop. On Linux the
  Docker Engine itself is free. If no container tool is possible, the fallback is an installer without Docker that
  bundles a portable R with the package and its dependencies, built for each system in the same matrix.
- GitHub Actions is free on public repositories. On a private one, minutes come from the monthly allowance, and macOS
  minutes cost about six times Linux ones, so build macOS only on tags.
- Pin runner and action versions and set `timeout-minutes` on every job; add Dependabot for action updates.

Reference: the guide "Compiling Windows apps with GitHub Actions" (30 Nov 2026), kept outside the repository:
workflow layout, runners, matrix builds, costs, releases on tags, code signing and troubleshooting. It covers
Windows only; macOS signing and notarization and Linux packaging need their own reading.

## T15: Model life tables, smaller additions

**Status (18 Dec 2026): not started.** Left out of T8 ("Not in this version"):
- **BESTFT as its own method:** given observed q(x) by age, find the model life table family and level that fit
  them best. The vendored code already has BESTFT (COMBIN uses it); it needs a way to enter observed q(x) and a
  results view comparing families.
- **Log-quad model life tables** (Wilmoth et al. 2012, from 5q0 and optionally 45q15) and **MortCast e0
  projections**.

## T16: Possible new module: base population for ages 0-9 (Basepop)

**Status (18 Dec 2026): proposal, not in the ToR. Confirm with the Division before building.**

**Concept.** Censuses usually undercount young children. Basepop rebuilds the population aged 0-9 at the census
date from the births of the previous ten years (women of childbearing age times fertility rates) and their survival
(a life table), and replaces the counted children with it. DemoTools: `basepop_five()` (five-year age groups, BPA
and BPE methods) and `basepop_single()` (single ages).

It is also step 3 of the census adjustment protocol (T17), which calls it through censusAdjust; build the two so
they share the inputs and the code.

**Fit with the app.** It belongs with the population-by-age tools: ODAP corrects the oldest ages, Basepop the
youngest. Same pattern as those modules: upload population by age and sex, choose settings, compare the counted
and adjusted populations in a chart, download, and run every group.

**Inputs to design.** Population by age and sex (required); fertility rates, life table and sex ratio at birth for
the ten years before the census, either uploaded or taken from WPP for a chosen country (as ODAP does for nLx),
with the WPP data loaded once per process (see the ODAP fix, `018c10d`).

## T17: New module: census adjustment protocol (censusAdjust)

**Status (18 Dec 2026): not started. Not in the ToR, but the Division sent it on 9 Nov 2026 as "the pending
project ... to be incorporated into ODAP" (it was first meant as a separate Shiny app).**

**Concept.** The UN Population Division's protocol to evaluate and adjust a census population by age and sex,
in one workflow per census (and per district), each step switched on or off:
1. **Post-enumeration survey (PES) adjustment:** correct the count for net under- or over-enumeration, in total and
   by age and sex, with the protocol's PES models or factors the user gives.
2. **Smoothing:** assess age heaping (the education level, mean years of schooling, sets how much) and smooth the
   ages with the best method; graduation to single ages by `graduate_mono` (default), Sprague or Beers (modified).
3. **Base population (Basepop, T16):** rebuild ages 0-9 from births and survival, using life tables, fertility rates
   and the sex ratio at birth (from WPP by default, or given by the user).
4. **Old ages:** extend the open age group to 100+ and, from an age the user picks, force an old-age redistribution
   (as ODAP does).
The results are the population at each stage (input, PES adjusted, extended, smoothed, Basepop adjusted, final) and
the charts comparing them.

**Code.** `remotes::install_github("sarahertog/censusAdjust")` (public, GPL-3, last pushed 15 Oct 2026). Main
entry: `census_workflow_for_one_census()`; steps in `census_workflow_adjust_pes()`, `..._adjust_smooth()`,
`..._adjust_basepop()`, `..._extend_OAG()`. The package data (`Covariates`, `TotNetEnum`, `DiffNCE1`, `DiffNCEAbr`,
about 33 MB) hold the PES models; the Division extended them to 2034 for censuses from 2024 on. Check that GitHub has
that version. Known issues from the Division's email:
- the workflow needs `keep_infants <- FALSE` set in the calling environment (an initialization bug in DemoTools'
  `smooth_age_5`; reported upstream);
- it takes five-year or abridged data, or both, but not single ages alone;
- the default is WPP inputs for the country (mortality, fertility, sex ratio at birth), with user inputs for any of
  them when available;
- the example script also uses DDSQLtools and ddharmony (UN data portal); the module should not need the portal.

**Test dataset (Uganda 2024 census, from the Division, 9 Nov 2026).** Kept outside the repository because the data
are not public: `../ODAP2026_censusadjust_test/` (next to `ODAP2026_demo_uganda/`).
- `UGA_2024_Census_Pop_Single.xlsx` (28,224 rows) and `UGA_2024_Census_Pop_Abridged.xlsx` (6,174 rows): population
  by district, sex and age.
- `Uganda_Districts_2024_Census_protocol_v2_PES_districts.xlsx` (147 districts): the settings per district
  (`adjust_pes`, `PES_factor_Total`, `adjust_smooth`, `graduation_method`, `EduYrs`, `adjust_basepop`,
  `force_old_age_redist`, TFR and e0 year ranges).
- `compute_Census_protocol.R`: the Division's script that runs the protocol on every district (read it as the
  reference for how the module should call the package).
- `reference_plots/`: the Division's PDF charts of each stage for both sexes (initial, single ages, five-year,
  final), to compare the module's results with.
Not attached, but read by the script: district life tables (`UGA_districts_MLT1_e0_adjusted.csv.gz`), fertility
(`UGA_districts_ASFR5_final.xlsx`), sex ratio at birth (`UGA_districts_SRB_predictions.xlsx`, `wpp_2024_SRB.csv`)
and years of schooling (`UGA_IPUMS_Census_EducYrs.xlsx`). Either ask the Division for them, or test with the WPP
defaults first (national inputs) and then with district inputs.

**Done when:** the full protocol runs in the app on the Uganda test data, for every district (grouped run and
all-groups download), each step can be switched on or off as in the settings file, and the stage totals and charts
match the Division's script and PDFs.

**Fit with the app.** It ties together tools ODAP already has separately (smoothing, graduation, old-age
redistribution) and adds PES and Basepop. Inputs follow the population-by-age modules; settings per group could come
from an uploaded settings file like the Division's.

---

## Open questions (resolve before or while doing T2–T4)
- Should the child mortality template take CD, CS, or both? (Planned: both, with CS converted.)
- Which country and data for the Task 1 demo (T6)?
- Error-return contract (Ivan ↔ Roy) for T1.
- Which reference should the checks use when implementations disagree (T10)?
