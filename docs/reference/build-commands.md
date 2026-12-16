# Commands for each build

This page gives the command for every build in this repo other than the monthly
pipeline, one section per build. The monthly pipeline and the tests are in
`CLAUDE.md` at the top of the repo.

This text was moved from `CLAUDE.md` on 2026-12-03 without changing its content.

## Run the Geocoding Workflow

The geocoder is Urban's **automated, S3-event-driven service**: submitting a
batch means putting a CSV (with a single-line `f_address` column) plus a form
JSON in `s3://geocoding-codestar-prod/data/input-data/` and `data/form-data/`;
a Lambda auto-starts the ArcGIS engine instance, results appear under
`data/output-data/` (FIFO), and the instance shuts itself down. No manual
activation anywhere. Full mechanics: `docs/reference/geocoder-service.md`.

```r
# Phase 1: Export address batches for geocoding
GEOCODING_MODE <- "export"
source("R/run_geocoding.R")

# ... submit batches to the geocoder service, retrieve outputs (see above) ...

# Phase 2: Merge geocoded results back into BMF
GEOCODING_MODE <- "merge"
source("R/run_geocoding.R")
```

For the **Unified BMF (master) geocoding**, the default monthly workflow is
the **delta** (R/unified_geocoding_delta.R, first live run 2026-08-11):
carry forward results for every address already in the published geocoded
artifact and submit only new addresses (~51K vs ~2.6M on a typical month).
It implements the bulk-run etiquette (windowed 3-in-flight submission,
S3-synced ledger at `geocoding/unified-bmf/runs/{run_id}/`, run-stamped
raw-output retention, ledger-driven resume that survives machine loss).

```r
# Stage + submit the delta (submit = FALSE default stages only)
UNIFIED_GEOCODING_MODE <- "delta"; DELTA_SUBMIT <- TRUE
source("R/run_unified_geocoding.R")

# Submit-as-window-opens, poll, archive raw outputs, download
UNIFIED_GEOCODING_MODE <- "retrieve"
source("R/run_unified_geocoding.R")

# Merge + publish (ADR 0042: v{YYYY_MM}/ + latest/ + dual-write aliases)
UNIFIED_GEOCODING_MODE <- "merge"
source("R/run_unified_geocoding.R")
```

The full re-export (`UNIFIED_GEOCODING_MODE <- "export"`) remains for
occasional full refreshes (e.g., to retry previously unmatched addresses).
Known bug in the geocoder service: form JSONs must carry ALL form keys
(empty/null where inapplicable) -- a form with a missing key stops the
Windows worker without any error (2026-08-11 incident). Write forms only
through `geocoder_write_form_json()` in `R/unified_geocoding_delta.R`, which
emits the full set; see "Known bugs in the service" in
`docs/reference/geocoder-service.md`.

## Run the Legacy BMF Pipeline
For NCCS legacy 501CX-NONPROFIT-PX BMF files (1989–2022 vintages). These
files use NCCS-curated column names that differ from the current IRS BMF
schema; the legacy pipeline harmonizes them and runs the same transforms.

```r
# Download a specific vintage from S3 (s3://nccsdata/legacy/bmf/):
LEGACY_BMF_YEAR  <- 2013
LEGACY_BMF_MONTH <- 7
source("R/run_legacy_pipeline.R")

# Or download the most recent legacy file from S3:
source("R/run_legacy_pipeline.R")

# Or process a local file (skips S3 download):
LEGACY_BMF_FILE <- "data/raw/legacy/BMF-2013-07-501CX-NONPROFIT-PX.csv"
source("R/run_legacy_pipeline.R")

# To list available legacy BMF files in S3:
source("R/config.R")
list_available_legacy_bmf_files()
```

Legacy outputs use a `bmf_legacy_YYYY_MM_*` prefix and upload to
`s3://nccsdata/{intermediate,processed}/bmf-legacy/YYYY_MM/` (separate
from the monthly current-BMF outputs at `bmf/YYYY_MM/`). The Phase 11 processed CSV
contains a slim per-file schema: only columns whose underlying input
was actually populated in the legacy file. The intermediate parquet
keeps the full schema for audit. See `docs/09-legacy-harmonization.qmd`
for the full design.

## Build the Master / Unified BMF
The Master BMF (being renamed the **Unified BMF**, ADR 0037) is a
single-row-per-EIN consolidation of every nonprofit ever observed across
both pipelines (current monthly + legacy). Each row carries the
most-recent vintage's contents plus `first_vintage_ym`, `last_vintage_ym`,
`first_year_in_bmf`, `last_year_in_bmf`, `bmf_vintages_observed`, and
`bmf_source`. Built via DuckDB `union_by_name` over the processed CSVs of
both pipelines; current wins on vintage_ym ties.

It also carries the additive coercion-safe EIN columns `ein_prefixed`
(`ein-XX-XXXXXXX`) and `EIN2` (`EIN-XX-XXXXXXX`) derived from the
unchanged canonical `ein` (ADR 0036; SQL mirror of `ein_to_prefixed()` /
`ein_to_ein2()` in `R/ein.R`), and emits a per-build ADR 0014
`_manifest.json` (commit, input hashes, row counts).

```r
source("R/run_master_pipeline.R")
```

Or on EC2:

```bash
bash scripts/run_master.sh
```

The build writes its files to `data/master/` and sends them to three S3
folders. `R/publish_unified_bmf.R` lists the folders and the files in each.
If the build stops because this month's dated folder already holds a
different build, nothing was sent. If an upload fails, call
`publish_unified_bmf()` again with the same files.

The older `s3://nccsdata/master/bmf/` was replaced under ADR 0037. See
`docs/11-master-bmf.qmd` for the full design.

## Build the per-state Data Marts
Splits the geocoded Master BMF into one parquet partition + one CSV
per US state/territory so end users can pull only the rows they need.
Partition key is `org_addr_state`; rows with missing state are
bucketed into `ZZ`.

```r
source("R/run_master_state_marts.R")
```

Outputs land in `data/master/state_marts/{parquet,csv}/` and upload to
`s3://nccsdata/master/bmf/state_marts/`. See `docs/12-state-marts.qmd`
for the full design.

## Build the County FIPS Crosswalk
Maps the geocoder's dirty county labels (`geo_county`) to canonical
Census county identity (5-char FIPS GEOID + `NAMELSAD`) so consumers can
canonicalize names and filter by a collision-proof key (e.g. Baltimore
city `24510` vs Baltimore County `24005`). Published as a **separate**
artifact: FIPS columns are deliberately NOT added to the Master BMF
(ADR 0016; avoids pinning consumers to a TIGER vintage). `sf`/`tigris`
are isolated to these scripts, never in pipeline runtime.

```bash
# One-time single S3 read of the geocoded master -> local cache:
eval "$(aws configure export-credentials --profile thiya --format env)"
Rscript scripts/read_county_points.R
# Resolve via TIGER name match + org-mass point-in-polygon:
Rscript scripts/build_county_fips_crosswalk.R        # TIGER_YEAR=2023 default
```

Outputs `data/crosswalks/county_fips_crosswalk.parquet` (one row per
`(geo_state_abbr, geo_county_raw)`; ~3,635 rows) plus a
`*_audit.csv` of the genuinely ambiguous/unresolved labels (independent
city vs namesake county, CT planning-region change, wrong-state source
labels). Publish with `source("R/publish_county_fips_crosswalk.R")`.
See `docs/13-county-fips-crosswalk.qmd` for the full design.

## Build the CBSA Crosswalk
Derived from the county FIPS crosswalk: maps each resolved county GEOID
to its OMB Core-Based Statistical Area (metropolitan/micropolitan). Uses
the authoritative OMB July-2023 delineation (Census "List 1"), same
geography vintage as TIGER 2023 (incl. CT planning regions). Consumers
chain the two: raw label → `county_fips` → CBSA.

```bash
Rscript scripts/build_cbsa_crosswalk.R   # DELINEATION_YEAR=2023 default
```

Outputs `data/crosswalks/cbsa_crosswalk.parquet` (one row per resolved
county GEOID; CBSA columns NA for rural counties) + `*_audit.csv`.
Publish with `source("R/publish_cbsa_crosswalk.R")`. See
`docs/14-cbsa-crosswalk.qmd`. The universe also folds in the nine CT
planning-region GEOIDs from the CT companion (below), so the CT chain
completes and the audit lists zero delineation counties absent from BMF.

## Build the CT Planning-Region Crosswalk
Connecticut companion: Census retired CT's 8 historical counties for 9
planning regions (`09110`–`09190`) in 2022, but the geocoder still emits
old `<name> County` labels that each span multiple regions, so they cannot
be resolved at the `(state, county)` grain. The county crosswalk marks all 8
as `deferred_ct_planning_region`; this artifact resolves them by **coordinate**
instead. A dense 0.01° lookup grid over CT (built purely from TIGER 2023, no
S3 read, like CBSA derives from OMB); consumers round `geo_lat`/`geo_lon` to
0.01° and join on `(lat2, lon2)`, then chain CBSA. Keeps the master FIPS-free
(ADR 0016).

```bash
Rscript scripts/build_ct_planning_region_crosswalk.R   # TIGER_YEAR=2023 default
```

Outputs `data/crosswalks/ct_planning_region_crosswalk.parquet` (one row per
CT-land cell; `geo_county_fips`/`geo_county_canonical` mirror the county
crosswalk, plus `lat2`/`lon2` keys + `area_share` + `straddle` flag) +
`*_audit.csv` (straddle/boundary cells). Publish with
`source("R/publish_ct_planning_region_crosswalk.R")`. See
`docs/15-ct-planning-region-crosswalk.qmd`. Rebuilding this requires
rebuilding the CBSA crosswalk afterward (it folds these GEOIDs in).

## Build the NTEE-resolved crosswalk
Per-EIN lookup that recovers a usable NTEE classification for orgs whose
`NTEE_CD` is blank in the current BMF but was populated in an earlier vintage
(motivating case: Carnegie Mellon 25-0969449, empty in current, `B43` in
legacy). Aggregates the **raw** NTEE code (vintage-invariant, so no legacy
reprocess) for each EIN across every vintage of both pipelines, cleans the
distinct codes once via the fixed `transform_ntee_code()`, and exposes four
views: `ntee_current` (may be NULL), `ntee_most_recent`, `ntee_modal`, and
`ntee_code_distribution` (JSON), each with `_subsector`/`_nteev2` plus
`n_distinct_codes`/`n_vintages_with_ntee`/`ntee_agreement`. "Expose all, no
opinionated pick" (ADR 0034); a separate join layer, NOT columns on the
master (ADR 0016).

```bash
eval "$(aws configure export-credentials --profile <profile> --format env)"
Rscript scripts/build_ntee_resolved_crosswalk.R
```

Reads only `(ein, ntee_code_raw)` from the all-columns intermediate parquets
of both pipelines via DuckDB `httpfs`: column projection pulls a small slice
of the ~36 GB, so it runs locally (no EC2). The heavy `GROUP BY` spills to
disk (the script sets `temp_directory` + `preserve_insertion_order=false` +
env-overridable `DUCKDB_MEMORY_LIMIT`/`DUCKDB_THREADS`) and `INSTALL`/`LOAD`s
the DuckDB `aws` extension (the `credential_chain` S3 secret needs it).
Outputs `data/crosswalks/ntee_resolved_crosswalk.{parquet,csv}` (the 640 MB
CSV is gitignored: distributed via S3 only). Publish with
`source("R/publish_ntee_resolved_crosswalk.R"); publish_ntee_resolved_crosswalk()`.
See `docs/16-ntee-resolved-crosswalk.qmd`. Rebuild after each new monthly
current BMF so `ntee_current` tracks the newest vintage.

## Build the address-geo-resolved crosswalk (census geography for the address history)
Census geography for every address in the address-resolved crosswalk, not
only the current one (nccs-contracts ADR 0051). One row per spell, keyed on
`spell_id` (the stable spell identifier, `R/address_spell_id.R`, also
published in the address history; never join the two on `spell_rank`). Same
columns as the census-geo-resolved crosswalk plus coordinates and a
plain-language `geo_match_level`. Spells with no street (pre-2009) are
listed with empty geography. Rebuilt about once a quarter, not monthly.

Four steps, from the repo root with AWS credentials in scope. The full
build (step 4) runs on EC2, never on a laptop: it downloads roughly 15 to
20 GB of Census boundary files. Starting size 64 GB of memory and 100 GB of
disk (an estimate, not yet measured on a full run; see the script header).
A trial limited to a few small states (`CENSUS_GEO_STATES="DE,RI"`) is fine
locally.

Steps 2 and 4 both stop unless the address history and the geocoded Unified
BMF end on the same month of BMF data. The month is read from the data
(`last_vintage` and `last_vintage_ym`), not from the manifests, whose
`vintage` field is the month the build ran. Rebuild the address history in
the same monthly run as the Unified BMF so the two never drift apart.

```r
# 1. The address history must carry spell_id and end on the same BMF month as
#    the Unified BMF: rebuild + validate it first
#    (Rscript scripts/build_address_resolved_crosswalk.R; scripts/validate_address_crosswalk.R).
# 2. Stage the geocoder run: distinct historical addresses, minus those the
#    geocoded Unified BMF already holds; DELTA_SUBMIT-style opt-in to submit.
source("R/config.R"); source("R/utils/logging.R"); source("R/address.R")
source("R/address_normalize.R"); source("R/quality/geocoding_checks.R")
source("R/unified_geocoding_delta.R"); source("R/address_history_geocoding.R")
prepare_address_history_geocoder_run(submit = FALSE)   # stage and inspect
prepare_address_history_geocoder_run(submit = TRUE)    # ... or submit up to 3 batches
# 3. Retrieve (same function as the monthly delta; polls, archives, keeps the window full)
retrieve_unified_geocoder_delta(geocoding_dir = ADDRESS_HISTORY_GEOCODING_DIR)
```

```bash
# 4. Assign blocks/ZCTA/district, check, write; then publish
Rscript scripts/build_address_geo_resolved_crosswalk.R
Rscript -e 'source("R/config.R"); source("R/manifest.R"); source("R/publish_address_geo_resolved_crosswalk.R"); publish_address_geo_resolved_crosswalk(dry_run = TRUE)'
```

The run shares the `runs/` folder and `LATEST_RUN` pointer with the Unified
BMF delta, so neither can start while the other has batches in flight (the
geocoder is one shared queue for all of Urban). First round: about 2.98M
addresses, four batches; later rounds send only addresses never seen before.
Working folder `data/geocoding/address_history/` (gitignored). Needs the
geocoded Unified BMF and the published census-geo-resolved crosswalk on disk
(`data/geocoding/unified/merged/`, `data/crosswalks/`); the build compares
current addresses against the census table and stops on any difference.

## Batch-process all legacy vintages on EC2
For running the legacy pipeline across every vintage in
`s3://nccsdata/legacy/bmf/`, use the EC2 batch scripts:

```bash
# One-shot environment bootstrap (Ubuntu 22.04)
bash scripts/setup_ec2.sh

# Run every legacy vintage serially (one Rscript subprocess per vintage)
bash scripts/run_all_legacy.sh                  # oldest first
bash scripts/run_all_legacy.sh --newest-first
SKIP_EXISTING=1 bash scripts/run_all_legacy.sh  # resume after a failure
```

Per-vintage logs land in `logs/legacy/`; a roll-up status TSV is at
`logs/legacy/run_summary.tsv`. See `docs/10-ec2-batch-processing.qmd`
for the full EC2 setup walkthrough.
