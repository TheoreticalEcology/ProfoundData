# User tests and regression comparison

Scripts to test ProfoundData before a release with a local copy of the PROFOUND database. They complement the unit tests in `ProfoundData/tests/testthat/`: they call the package as a user would, including typical mistakes, and compare its results with an older package version. They are not part of the R package.

| Script | Purpose |
|---|---|
| `userTest.R` | Calls all exported functions with valid and invalid arguments and records for each call whether it behaved as expected (runs without error; stops; or stops, warns or reports an error). Also prints value ranges, writes plots, and prints database values that looked suspicious in earlier tests. |
| `regressionRun.R` | Runs a fixed set of about 130 calls with one installed package version and stores, per call, the result, messages, warnings, error and elapsed time, plus the arguments of all exported functions. |
| `regressionCompare.R` | Compares two such runs (e.g., the last CRAN release and the development version). |

Outputs go to `output/`, which is not committed (see `.gitignore`).

## Requirements

- A local copy of the database (`downloadDatabase()`); the environment variable `PROFOUND_DB` is set to the path of `ProfoundData.sqlite`, as for the unit tests.
- Last run for version 0.3.0: database version 0.3, R 4.6.2 on Windows.

## User test

From this folder, with the package version to test installed (or in a library named by `PROFOUND_LIB`):

```sh
mkdir -p output
Rscript userTest.R > output/userTest.log 2>&1
Rscript userTest.R setup arguments   # only some sections
Rscript userTest.R report            # reportDB(), takes 10 to 25 min
```

Sections: `setup` (setDB, browseData), `datasets` (getData for every dataset at a site with and one without flux data), `arguments` (period, variables, quality, collapse, forcing, species, wrong arguments), `summaries` (summarizeData, plotData, queryDB), `netcdf` (writeSim2netCDF), `plausibility` (database values), `report` (reportDB, not run by default). Without arguments, all sections except `report` run (about 220 calls). With versions up to 0.3.0 this takes about 15 to 35 min, mostly for the `browseData()` calls that read the database view OVERVIEW_EXTENDED (one to several minutes each); newer versions do not read this view and are faster.

Results: `output/userTest_results.csv` (one row per call with expected and observed behaviour and PASS/FAIL), plots `output/p*.png`, netCDF files in `output/nc/`. A FAIL is not necessarily a bug, but each one should be looked at; the summary at the end of the log lists them.

## Regression comparison against an older version

Install both versions into separate libraries, e.g. the older one from its git tag:

```sh
mkdir -p output/lib-old output/lib-new output/src-old
git -C ../.. archive v0.2.1.0 ProfoundData | tar -x -C output/src-old
R CMD INSTALL -l output/lib-old output/src-old/ProfoundData
R CMD INSTALL -l output/lib-new ../../ProfoundData
Rscript regressionRun.R output/lib-old output/run-old.rds > output/run-old.log 2>&1
Rscript regressionRun.R output/lib-new output/run-new.rds > output/run-new.log 2>&1
Rscript regressionCompare.R output/run-old.rds output/run-new.rds > output/compare.txt
```

With version 0.3.0 a run takes about 20 min, with newer versions less (version 0.2.1 up to about 50 min, because `browseData("DATASETS", variables = TRUE)` takes 8 to 27 min there). Calls that a version does not support are recorded as errors. Elapsed times are from a single run and depend on the load of the computer, so differences of less than about a factor of two are not meaningful.
