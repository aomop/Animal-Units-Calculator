# Tests

The suite uses [testthat](https://testthat.r-lib.org) (3rd edition) and
`shiny::testServer()`. GitHub Actions runs it on every push and pull request
(`.github/workflows/tests.yaml`).

## Running

From the repository root:

```r
testthat::test_local()          # everything
testthat::test_local(filter = "calc")  # one file, e.g. test-calc.R
```

or `devtools::test()` / Ctrl+Shift+T in RStudio.

## Layout

| File | What it covers |
|---|---|
| `test-calc.R` | `calc_aus()`, `au_components()`, `numify()`, `K_CONST` (R/calc.R) |
| `test-normalize.R` | grass proportion → percent conversion and clamping |
| `test-guess-columns.R` | auto-detection of the grass % and dry weight columns |
| `test-mod_params.R` | parameter module inputs and UI choices |
| `test-mod_data.R` | upload, sheet reading, column cleaning, validation messages |
| `test-mod_results.R` | Calculate flow, "inputs changed" gating, CSV export |
| `test-mod_table.R` | the cleaned-data table and its empty states |
| `test-app.R` | UI builds, whole app calculates end to end |
| `helper-fixtures.R` | fixture paths, fake uploads, mock module inputs |
| `fixtures/` | `sample_vegetation.xlsx` and the script that makes it |

## Adding tests

- Put pure logic (no `input`/`output`) in `R/calc.R` or a similar file and test
  it directly. That is faster and clearer than going through a module.
- For a module, call `shiny::testServer(moduleServer, args = list(...), { ... })`.
  Use `session$setInputs()` for the module's own inputs and the
  `mock_data_inputs()` / `mock_parameter_inputs()` helpers for inputs that come
  from other modules. Each mock value is a `reactiveVal`, so you can change it
  and call `session$flushReact()`.
- `updateSelectInput()` does nothing inside `testServer()`, so set the
  selections yourself with `session$setInputs()`.
- If you change the fixture, edit `fixtures/make-fixtures.R`, rerun it
  (`Rscript tests/testthat/fixtures/make-fixtures.R`, needs `writexl`) and
  update the expected numbers in `helper-fixtures.R`.
