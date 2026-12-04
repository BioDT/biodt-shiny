# BioDT Shiny: agent guide

R Shiny app for [app.biodt.eu](https://app.biodt.eu), built on [Rhino](https://appsilon.github.io/rhino/) with `box` modules. Each prototype Digital Twin (pDT: grassland, honeybee, forest, ces, cwr, ias, rtbm, disease_outbreaks) is a self-contained module tree mounted as a tab in `app/main.R`. Setup and data access live in `README.md`; grassland pipeline design in `docs/grassland-workflow-analysis.md`.

## Layout rules

- `app/view/<pdt>/`: Shiny modules (UI + server). `<pdt>_main.R` is the pDT's entry, wired into `app/main.R`.
- `app/logic/<pdt>/`: plain R functions. Keep new logic **Shiny-free**: take values in, return values out. Collaborators with side effects (waiter, i18n, process runners) are **injected** as arguments, as `app/logic/grassland/native_pipeline.R` does with `waiter`, `i18n` and `step_runner`, so tests pass fakes. Older logic files import `shiny`; leave them unless the task is refactoring them.
- `app.R` is Rhino's entrypoint. Leave it as is.
- `app/styles/main.scss` → `app/static/css/app.min.css` via `rhino::build_sass()`. `app/js/index.js` → `app/static/js/app.min.js` via `rhino::build_js()`. Edit sources, rebuild, commit both. The other `app/js/*.js` files are loaded raw with `includeScript()` in `app/main.R` and need no build.
- `app/scripts/` holds standalone CLI scripts (they use `library()`); they are not part of the app.

## box modules

- Every export carries `#' @export`; unexported functions are private to the file.
- Two `box::use()` calls per file: packages first, then `app / ...` modules. End lists with a trailing comma. Import named functions (`shiny[NS, moduleServer]`) or a namespace (`shiny`, then `shiny$tags`); `pkg[...]` wildcard imports fail lint. Over 8 named functions from one package: switch to the namespace form.
- Module paths are absolute from the project root (`app / logic / grassland / prepared_inputs[...]`); within one pDT folder, relative `. / sibling` is fine.
- New packages: `renv::install()`, add a `library(pkg)` line to `dependencies.R`, then `renv::snapshot()`. Commit `renv.lock` and `dependencies.R` together.

## Shiny module conventions

- Name pairs `<thing>_ui(id, i18n)` and `<thing>_server(id, ...)`. Every UI function takes `i18n`; pass `session_dir` to servers that write run outputs.
- Wrap every input/output id in `ns()`. JS that targets an element needs the namespaced id.
- Pass reactives (not their values) between modules; gate on `req()`. Heavy pDT work starts only when its tab is selected: see the `tab_*_selected` reactiveVal pattern in `app/view/grassland/grassland_main.R`.
- Long runs: show progress with `app/logic/waiter.R` (`waiter_text()`, `update_waiter_status()`), and run work off the main R process (`callr::r_bg`, see `app/logic/grassland/pipeline_job.R`) so other sessions stay responsive.

## i18n

Every user-visible string goes through `i18n$translate("English text")`; the English text is the key. A new key needs an entry in `app/translations/translations.json` with all 15 languages, in the order of the `languages` array. That order must match `pairs_lang_flag` in `app/main.R`. Non-English strings are AI-generated; mark new ones in the PR description so a native speaker can review.

## Config, paths, executors

- Values come from `config.yml` via `config$get()`, selected by `R_CONFIG_ACTIVE` (`dev`, `prod`, `local_docker`, `k8s`). Secrets (`CDSAPI_KEY`, `HDA_*`, `KUBERNETES_*`) arrive as env vars from the gitignored `.Renviron`, never from tracked files.
- `data_path` is **read-only** input data (a LifeWatch S3 mount in production). `base_path` is the **writable** root for per-session output. Write only under `session_dir` (inside `base_path`).
- External model runs branch on `config$get("executor")`: `"docker"` (local, needs `/var/run/docker.sock`) or `"k8s"` (`app/logic/<pdt>/k8s.R`). A new model run supports both branches and errors on any other value. Two pDTs are exceptions and ignore `executor`, always running models bundled in the app image: Grassland (`app/logic/grassland/pipeline_job.R`) and Disease Outbreaks (swifco-rs, `app/logic/disease_outbreaks/native_model.R`, driver `docker/disease_outbreaks/shiny.py`).
- Model input/output files are UTF-8 with non-ASCII headers (`PAR[µmolm-2s-1]`). Read them with `readr` or `read.delim(..., encoding = "UTF-8")` so column matching works in any locale, including `C`. Test fixtures write them with `write_tab_file()` in `tests/testthat/grassland_prepared_fixture.R`.
- `app/data/` is gitignored and must be requested from maintainers. Tests never read it; they build fixtures in `tempdir()`, as `tests/testthat/grassland_prepared_fixture.R` does.

## Verify before calling work done

Run from the project root in R. The host renv library may be incomplete; run `renv::restore()` first, or run the checks inside `ghcr.io/biodt/shiny-base:latest`, the image CI uses. The app image builds on the slimmer `ghcr.io/biodt/shiny-base:runtime` tag, which lacks Node.js and Cypress (both targets live in `containers/base/Dockerfile`).
1. `rhino::lint_r()`: zero new lints in touched files. Lint caps lines at 100 characters, while `air.toml` formats to 120; the lint limit wins.
2. `rhino::test_r()`: green. New logic gets a `tests/testthat/test-<pdt>-<topic>.R` that imports it as `.. / .. / app / logic / <pdt> / <file>[fn]`; module servers can use `shiny::testServer()`.
3. Touched SCSS or `app/js/index.js`: `rhino::build_sass()` / `rhino::build_js()` succeed and the rebuilt `app/static` files are staged.
4. Touched UI: launch with `shiny::runApp(port = 7878)` (or `docker compose up`, port 7860) and open the changed tab. Cypress e2e lives in `tests/cypress` (`rhino::test_e2e()`).
