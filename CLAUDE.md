# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Project Overview

This repository contains code for harmonizing IRS Business Master File (BMF) data - extracts of nonprofit organizations exempt from federal income tax. The pipeline:
1. Downloads BMF from S3 bucket (Lambda ingests monthly from IRS)
2. Transforms raw fields through standardized cleaning functions
3. Creates lookup table joins for code definitions
4. Outputs a unified BMF consolidating ~1.9M nonprofit records

**Documentation**: https://urbaninstitute.github.io/nccs-data-bmf/index.html

## Commands

### Run the tests
```bash
Rscript -e 'testthat::test_dir("tests/testthat")'
```
Introduced by ADR 0048 (NTEE-V2 x00 rule). Keep green; add a test for every
transform rule you touch.


### Run the Data Pipeline
```r
# In R/RStudio - runs the full BMF processing pipeline
# Downloads most recent BMF from S3 by default
source("R/run_pipeline.R")

# To process a specific month:
BMF_YEAR <- 2025
BMF_MONTH <- 1
source("R/run_pipeline.R")

# To list available BMF files in S3:
source("R/config.R")
list_available_bmf_files()
```

### Pipeline Configuration
Control flags in `run_pipeline.R`:
- `ENABLE_CHECKPOINTS` - Save intermediate states to parquet (default: TRUE)
- `STRICT_QUALITY_GATES` - Stop on validation failures (default: TRUE). Since 2026-09-16 (backlog Z9) this also stops the run, before any upload, when the post-transformation quality report fails: rows lost, an empty EIN, or a column emptied by a transform while its source had values. Set FALSE only for a deliberate, known case.
- `ENABLE_S3_UPLOAD` - Upload results to S3 (default: TRUE)
- `CHECKPOINT_DIR` - Directory for checkpoints (default: "data/checkpoints")

### Run any other build
`docs/reference/build-commands.md` gives the command for every other build, one
section per build. Read the section for a build before you run it. It covers:
- the geocoding workflow
- the legacy BMF pipeline
- the Master / Unified BMF
- the per-state Data Marts
- the County FIPS, CBSA and CT Planning-Region crosswalks
- the NTEE-resolved crosswalk
- the address-geo-resolved crosswalk (census geography for the address history)
- batch processing of all legacy vintages on EC2

### Build Documentation
```bash
# Generate HTML guidebook from Quarto
cd docs && quarto render
```

## Architecture

### Data Flow
```
S3 (raw/bmf/YYYY-MM-BMF.csv) → Download → Transform → Validated BMF (parquet)
```

### Pipeline Phases
1. **Extraction** - Download BMF from S3
2. **Pre-validation** - Validate raw structure and required columns
3. **Identity** - Transform EIN, names, address, ruling date
4. **Classification** - Join lookup tables for affiliation, deductibility, foundation, organization, status codes
5. **Activity** - Unpivot activity codes and parse NTEE codes
6. **Temporal** - Parse tax period and accounting period dates
7. **Financial** - Process asset/income codes and amounts
8. **Filing** - Transform filing requirement codes
9. **Post-validation** - Generate quality report with completeness metrics
10. **Intermediate Output** - Save parquet with all columns to intermediate/ folder in S3
11. **Processed Output** - Save CSV without raw columns to processed/ folder in S3

### Key Files
`docs/reference/key-files.md` lists the main files in `R/` and `scripts/` and
says what each one does. Read it before you change or add a pipeline file.

### Transformation Pattern
Each transformation function:
1. Copies input data (avoids side effects)
2. Validates required columns exist
3. Type-converts and cleans values
4. Joins lookup tables via `data.table` keys for definitions
5. Returns transformed data.table

### Lookup Tables
- Master workbook: `data/lookup/bmf_code_lookup.xlsx` (multiple sheets)
- Individual CSVs: `data/lookup/*_lookup.csv`
- Accessed via `lookup_ls$<sheet_name>` after `config.R` loads them

### Dimension Tables
Multi-valued fields (activity codes, classification codes) create SCD Type 2 dimension tables with EIN as the grain, then aggregate back to main table.

### Checkpoints
Pipeline saves intermediate states for recovery and debugging. Checkpoint numbers are offset from phase numbers because Phase 1 (extraction) has no checkpoint:

| Checkpoint | Saved After Phase |
|------------|-------------------|
| `01_raw` | Phase 2: Pre-transformation validation |
| `02_identity` | Phase 3: Identity transformations |
| `03_classification` | Phase 4: Classification transformations |
| `04_activity` | Phase 5: Activity transformations |
| `05_temporal` | Phase 6: Temporal transformations |
| `06_financial` | Phase 7: Financial transformations |
| `07_filing` | Phase 8: Filing requirement transformations |

**Recovery functions:**
- `load_checkpoint("02_identity")` - Resume from checkpoint
- `list_checkpoints()` - View available checkpoints

## Output

**Local files:**
- `data/intermediate/bmf_YYYY_MM_intermediate.parquet` - All columns (raw + transformed)
- `data/processed/bmf_YYYY_MM_processed.csv` - Transformed columns only
- `data/processed/bmf_YYYY_MM_data_dictionary.csv` - Column metadata and stats
- `data/quality/bmf_YYYY_MM_quality_report.json` - Quality metrics
- `data/geocoding/YYYY_MM/merged/bmf_YYYY_MM_geocoded.parquet` - Geocoded BMF

**S3 upload (if enabled):**
- `intermediate/bmf/YYYY_MM/bmf_YYYY_MM_intermediate.parquet` - All columns
- `intermediate/bmf/YYYY_MM/bmf_YYYY_MM_quality_report.json`
- `processed/bmf/YYYY_MM/bmf_YYYY_MM_processed.csv` - Transformed only
- `processed/bmf/YYYY_MM/bmf_YYYY_MM_data_dictionary.csv` - Column metadata
- `processed/bmf/YYYY_MM/bmf_YYYY_MM_quality_report.json`
- `geocoding/bmf/YYYY_MM/merged/bmf_YYYY_MM_geocoded.parquet` - Geocoded BMF
- `geocoding/bmf/YYYY_MM/merged/bmf_YYYY_MM_geocoded.csv`
- `README.md` - Bucket documentation (uploaded by `upload_s3_readme()`)

**S3 bucket documentation:**
- `data/s3-readme/README.md` - Version-controlled README uploaded to bucket root

## Published artifacts

Some artifacts in this repo are part of a stable contract with downstream
consumers. Treat their S3 paths as a public API: do not rename, do not move,
and re-publish whenever the local source changes.

**Contract-change guard (ADR 0022).** A PR that touches what/where this repo
publishes — or the schema/manifest shape — must acknowledge the
[`nccs-contracts`](https://github.com/UrbanInstitute/nccs-contracts) impact, or
CI fails. The `.github/workflows/contracts-guard.yml` caller (a thin wrapper over
the reusable guard in `nccs-contracts`) fires on PRs that change
`R/publish_*.R`, `R/run_*.R`, `R/master_*.R`, `R/config.R`, `R/manifest.R`, or
`scripts/build_*.R`. To pass: add an `ADR NNNN` breadcrumb to a commit message
or the PR body and queue the `nccs-contracts` reconcile, **or** add the
`contracts-ack` label if there is genuinely no contract impact. The guard checks
*acknowledgment, not correctness*. Keep the caller's `paths_regex` in sync with
`nccs-contracts/scripts/reconcile.sh`. See `nccs-contracts/CONTRIBUTING.md`.

### Paths, build commands and republish rules
`docs/reference/published-files.md` gives the S3 path, the build command and the
republish rule for each set of published files: the geography crosswalks, the
address history and its geography, the NTEE-resolved crosswalk, and the BMF
lookup tables. Read it before you change or publish any of them.

## Key Dependencies

- `data.table` - Primary data manipulation (chosen for speed with ~2M rows)
- `arrow` - Parquet file I/O for checkpoints and output
- `aws.s3` - S3 bucket operations for downloading BMF
- `openxlsx` - Excel lookup file reading
- `here` - Project-relative paths
- `purrr` - Functional iteration
- `stringr` - String manipulation
- `lubridate` - Date parsing
- `jsonlite` - Quality report serialization

## Data Sources

BMF files are downloaded from S3 bucket `nccsdata`:
- Path: `raw/bmf/YYYY-MM-BMF.csv`
- A Lambda function ingests monthly BMF files from IRS and deposits them here
- Use `list_available_bmf_files()` to see available months

## Conventions

- Use `here::here()` for all file paths
- Transformation functions should be pure (copy input, don't modify in place)
- New field transforms go in dedicated `R/<field_name>.R` files
- Add corresponding lookup data to Excel workbook or CSV
- Call new transforms from `run_pipeline.R` in logical sequence

## Shared workstream context

This is one of the NCCS core data repos. The shared architecture &
data-engineering doctrine (change management, the machinery-enforced quality
bar, canonical-mapping discipline, source/geography rules) is single-sourced in
the home Claude folder and imported here:

@~/.claude/nccs-architecture-context.md
