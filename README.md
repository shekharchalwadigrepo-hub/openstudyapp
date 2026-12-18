# openstudyapp

Interactive explorer for validation reports produced by the [openstudyval](https://cran.r-project.org/package=openstudyval) package.

**Author:** Shekhar Eranna Chalwadi  
**Email:** skrchalwadicg@gmail.com  
**GitHub:** [shekharchalwadigrepo-hub/openstudyapp](https://github.com/shekharchalwadigrepo-hub/openstudyapp)

## Features

- Persistent named filter views (saved to disk)
- Multi-report comparison with visual diff highlighting
- Dark / light theme switcher
- Export current view as HTML report
- Soft integration hooks for `definecore` and `clintrace`
- Severity / domain filters + presets
- Column chooser
- Optional source-row lookup
- CSV / Excel export
- Deployment helpers

## Installation

```r
install.packages("openstudyapp_0.1.0.tar.gz", repos = NULL, type = "source")
```

## Examples

### 1. Quick start with bundled example

```r
library(openstudyapp)
run_openstudyapp()
# Then click "Load Example Report"
```

### 2. With a real openstudyval report

```r
library(openstudyval)
library(openstudyapp)

report <- validate_submission(example_study("sdtm"), standard = "SDTM")
run_openstudyapp(report)

# With source-row lookup
run_openstudyapp(report, study_path = example_study("sdtm"))
```

### 3. From a saved CSV

```r
write_validation_report(report, "validation-report.csv")
run_openstudyapp("validation-report.csv")
```

### 4. Programmatic access

```r
issues <- example_issues()
head(issues)

# Or
issues <- read_osv_report("validation-report.csv")
```

### 5. Deployment

```r
deploy_openstudyapp()
```

See `vignette("getting-started", package = "openstudyapp")` for more details.
