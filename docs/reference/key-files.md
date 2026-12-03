# Key files

This page lists the main files in `R/` and `scripts/` and says what each one
does.

This text was moved from `CLAUDE.md` on 2026-12-03 without changing its content.

**Core Infrastructure:**
- `R/run_pipeline.R` - Main orchestration (11 phases)
- `R/config.R` - S3 configuration, lookup table loading, upload functions
- `R/checkpoints.R` - Save/load intermediate states
- `R/input_validation.R` - Shared validation functions
- `R/utils/logging.R` - Structured logging utilities
- `R/utils/transform_utils.R` - Reusable transformation helpers
- `R/utils/render_quality_report_index.R` - Regenerates `docs/quality-reports/index.html` from files on disk; called by every pipeline after rendering its HTML quality report

**Geocoding Workflow:**
- `R/run_geocoding.R` - Per-month geocoding orchestrator (export/merge modes)
- `R/geocoding_export.R` - Prepare address batches for Urban geocoder
- `R/geocoding_merge.R` - Merge geocoded results back into processed BMF
- `R/run_unified_geocoding.R` - Master BMF geocoding orchestrator (export/merge modes)
- `R/unified_geocoding.R` - Address dedup + batch export and merge for the Master BMF
- `R/quality/geocoding_checks.R` - Geocoding quality validation

**Quality Gates:**
- `R/quality/pre_checks.R` - Pre-transformation validation (defines `BMF_REQUIRED_COLUMNS` and `BMF_LEGACY_MIN_COLUMNS`)
- `R/quality/post_checks.R` - Post-transformation quality reporting. `passed` is FALSE on row loss, empty critical fields (`ein`), or emptied columns (`find_emptied_columns()`, compared with the pre-check's `nonempty_counts` through `SOURCE_COLUMN_MAP`). Both runners stop on a failed report (hard gate, Z9).
- `R/quality/legacy_pre_checks.R` - Relaxed pre-validation for legacy BMF mode

**Legacy BMF Harmonization (501CX-NONPROFIT-PX, 1989–2022):**
- `R/run_legacy_pipeline.R` - Legacy orchestrator (mirrors `run_pipeline.R` with harmonization at Phase 1.5 and slim Phase 11 output)
- `R/legacy_bmf_adapter.R` - `harmonize_legacy_bmf()`, `compute_legacy_output_columns()`, crosswalk loader (incl. truncated-parse sanity check)
- `data/crosswalks/XWALK-BMF-V2.0.csv` - Legacy → current schema mapping (canonical; 78 rows)
- `data/crosswalks/legacy_column_inventory.csv` - Long-format inventory of all 47 columns observed across 73 scraped dictionaries
- `data/crosswalks/legacy_dictionaries_index.csv` - Index of fetched dictionaries (incl. unavailable pages)
- `data/crosswalks/legacy_dictionaries_raw/` - 73 per-dictionary parsed CSVs
- `data/lookup/ntee_legacy_5char_lookup.csv` - Vendored NCCS pre-2003 5-char NTEE → NTEEv2 crosswalk (1,597 rows)
- `scripts/scrape_legacy_dictionaries.py` - Reproducible scraper for the NCCS catalog
- `scripts/check_ntee_legacy_coverage.R` - Diagnostic for legacy 5-char NTEE crosswalk coverage

**Master BMF (one row per EIN, all vintages combined):**
- `R/run_master_pipeline.R` - DuckDB-based orchestrator
- `R/master_bmf_builder.R` - Discovery, stack via `union_by_name`, dedup with window function (current wins on vintage_ym ties)
- `R/quality/master_post_checks.R` - Master-specific quality report (EIN-uniqueness gate, source coverage, vintage histogram, completeness)

**Per-state Data Marts (geocoded master split by state):**
- `R/run_master_state_marts.R` - Orchestrator
- `R/master_state_marts.R` - `build_master_state_marts()`: Hive-partitioned parquet + per-state CSV writer

**County FIPS, CBSA & CT Planning-Region Crosswalks (geocoder county labels → Census geography):**
- `scripts/read_county_points.R` - Single S3 read of the geocoded master → local point cache
- `scripts/build_county_fips_crosswalk.R` - `sf`/`tigris` resolution (TIGER name match + org-mass point-in-polygon); writes the county crosswalk parquet/csv + audit. CT `<name> County` labels → `deferred_ct_planning_region` (resolved by coordinate via the CT companion, not by name)
- `scripts/build_cbsa_crosswalk.R` - Derives county→CBSA from the county crosswalk + OMB List 1 delineation; folds the CT companion's 9 planning-region GEOIDs into the universe
- `scripts/build_ct_planning_region_crosswalk.R` - Dense 0.01° CT lookup grid (TIGER 2023 only, no S3); coordinate → planning-region GEOID + `straddle` flag
- `R/publish_crosswalk.R` - Generic crosswalk publisher (parquet + csv + ADR 0014 manifest, idempotent)
- `R/publish_county_fips_crosswalk.R` / `R/publish_cbsa_crosswalk.R` / `R/publish_ct_planning_region_crosswalk.R` - Thin wrappers → `s3://nccsdata/crosswalks/{county-fips,cbsa,ct-planning-region}/`
- `data/crosswalks/county_fips_crosswalk.{csv,parquet}` + `_audit.csv` - County artifact (ambiguous/unresolved/deferred labels audited)
- `data/crosswalks/cbsa_crosswalk.{csv,parquet}` + `_audit.csv` - CBSA artifact (rural tally + delineation counties absent from BMF)
- `data/crosswalks/ct_planning_region_crosswalk.{csv,parquet}` + `_audit.csv` - CT companion (coordinate grid; straddle cells audited)

**NTEE-resolved crosswalk (per-EIN NTEE recovered across all vintages):**
- `scripts/build_ntee_resolved_crosswalk.R` - DuckDB aggregate of raw NTEE across both pipelines' intermediate parquets; cleans distinct codes via `transform_ntee_code()`; writes per-EIN current/most-recent/modal/distribution views. Runs locally (column projection + disk spill); no EC2
- `R/publish_ntee_resolved_crosswalk.R` - Thin wrapper over `R/publish_crosswalk.R` → `s3://nccsdata/crosswalks/ntee-resolved/`
- `data/crosswalks/ntee_resolved_crosswalk.parquet` - Local artifact (CSV sibling is ~640 MB, gitignored; both distributed via S3)

**Census-geo-resolved crosswalk (per-EIN census block, ZCTA, congressional district; ADR 0045):**
- `scripts/build_census_geo_resolved_crosswalk.R` - State-by-state point-in-polygon (sf + tigris, cached TIGER/Line) of address-level geocodes against 2020 and 2010 blocks, national ZCTA 2020 and congressional districts; county-consistency gate against the county-fips crosswalk. Laptop-scale, no EC2. `CENSUS_GEO_STATES="DE,RI"` for a trial
- `R/census_geo_resolved.R` - Pure helpers (which tiers get a block, GEOID prefix derivations, the gate); unit-tested without downloads
- `R/publish_census_geo_resolved_crosswalk.R` - Publishes `v{YYYY_MM}/` (parquet) + `latest/` (parquet, CSV, dictionary) under `s3://nccsdata/crosswalks/census-geo-resolved/`
- `data/crosswalks/census_geo_resolved_crosswalk*` - Local outputs (gitignored; distributed via S3)

**EC2 batch scripts:**
- `scripts/setup_ec2.sh` - One-shot bootstrap (R, system libs, AWS CLI, Quarto, R packages)
- `scripts/run_all_legacy.sh` - Serial/parallel driver for every legacy vintage (`JOBS=N`, `SKIP_VINTAGES`, `SKIP_EXISTING`)
- `scripts/run_master.sh` - Driver for the master BMF build

**Transforms by Category:**
- **Identity**: `ein.R`, `organization_name.R`, `dba_name.R`, `ico_name.R`, `address.R`, `ruling_date.R`, `group_exemption_number.R`
- **Classification**: `affiliation_code.R`, `deductibility_code.R`, `foundation_code.R`, `organization_code.R`, `status_code.R`, `accounting_period.R`, `transform_code.R`, `subsection_classification_codes.R`
- **Activity**: `activity_code.R`, `transform_ntee_code.R`
- **Temporal**: `transform_tax_period.R`
- **Financial**: `financial_codes.R`, `asset_amount.R`
- **Filing**: `filing_requirement_code.R`
