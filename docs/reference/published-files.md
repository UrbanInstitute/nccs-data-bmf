# Files this repo publishes to S3

This page gives, for each set of files this repo publishes, its S3 path, the
command that builds it and the rule for publishing it again. The rule that a
pull request must acknowledge a change to these files is in `CLAUDE.md`, in the
section on published files.

This text was moved from `CLAUDE.md` on 2026-12-03 without changing its content.

## Geography crosswalks → S3

Path contract (each prefix holds `*.parquet` + `*.csv` + ADR 0014 `_manifest.json`):

- `s3://nccsdata/crosswalks/county-fips/`: geocoder county label →
  county FIPS GEOID + canonical `NAMELSAD` (TIGER 2023). Built by
  `scripts/build_county_fips_crosswalk.R` from the geocoded master.
- `s3://nccsdata/crosswalks/cbsa/`: county FIPS → CBSA (metro/micro).
  Derived from the county crosswalk + OMB 2023 delineation by
  `scripts/build_cbsa_crosswalk.R`.
- `s3://nccsdata/crosswalks/ct-planning-region/`: CT coordinate
  (`lat2`, `lon2`) → planning-region GEOID. Built from TIGER 2023 by
  `scripts/build_ct_planning_region_crosswalk.R`. Resolves CT, whose
  old-county labels are `deferred_ct_planning_region` in the county
  crosswalk. CT chain: raw coord → planning region → CBSA.

Consumers join these themselves (ADR 0016 consumer-composes); FIPS/CBSA
columns are deliberately NOT added to the Master BMF (avoids pinning a
TIGER vintage). All publish via `R/publish_crosswalk.R` (idempotent
sha256). **Maintenance rule**: re-run the matching
`R/publish_{county_fips,cbsa,ct_planning_region}_crosswalk.R` after
rebuilding any local artifact, and keep all three on the same geography
vintage (TIGER year ↔ OMB delineation year) so GEOIDs match. The three
are coupled: rebuilding the CT companion or the county crosswalk requires
rebuilding the CBSA crosswalk afterward (its universe folds in both).

## Address history and its geography → S3

- `s3://nccsdata/crosswalks/address-resolved/`: one row per (EIN, address
  spell), every address an organization has had (ADR 0041/0042). Carries
  `spell_id` (ADR 0051), the stable join key.
- `s3://nccsdata/crosswalks/address-geo-resolved/`: census geography per
  spell (ADR 0051), keyed on `spell_id`. Built by
  `scripts/build_address_geo_resolved_crosswalk.R`, published via
  `R/publish_address_geo_resolved_crosswalk.R`; `latest/` also carries a
  10,000-row sample for reviewers. The manifest records the sha256 of the
  address history it was built from. Rebuilt about quarterly; between
  rebuilds new spells go unmatched on `spell_id`, never mismatched.

## NTEE-resolved crosswalk → S3

Path contract (prefix holds `*.parquet` + `*.csv` + ADR 0014 `_manifest.json`):

- `s3://nccsdata/crosswalks/ntee-resolved/`: per-EIN NTEE recovered across
  every vintage of both pipelines. Built by
  `scripts/build_ntee_resolved_crosswalk.R` from the intermediate parquets;
  published via `R/publish_ntee_resolved_crosswalk.R`. Consumers join by
  `ein` (ADR 0016 consumer-composes; NTEE fields are deliberately NOT added
  to the Master BMF). Also carries the additive coercion-safe EIN columns
  `ein_prefixed` + `EIN2` (ADR 0036; from the unchanged canonical `ein` via
  `R/ein.R`). **Maintenance rule**: rebuild + re-publish after each
  new monthly current BMF so `ntee_current` tracks the newest vintage; the
  legacy half is static. The manifest records the input prefixes and the
  sha256 of `transform_ntee_code.R` + the legacy 5-char lookup, so a change
  to the cleaner or that lookup is visible in published provenance. See ADR
  0034 and `docs/16-ntee-resolved-crosswalk.qmd`.

- `s3://nccsdata/crosswalks/census-geo-resolved/{v{YYYY_MM},latest}/`: per-EIN
  census block (2020 and 2010 boundaries), ZCTA 2020 and congressional
  district from the geocoded Unified BMF (ADR 0045). Tract, block group,
  county and state are prefixes of the block GEOID, derived by the consumer.
  Address-level geocodes only; the rest are NA. Rebuild + re-publish after
  each geocoded Unified BMF publish. See `docs/17-census-geo-resolved-crosswalk.qmd`.

## BMF lookup tables → S3

Path contract:

- `s3://nccsdata/unified/bmf/ein-index/v{YYYY_MM}/{prefix}.json` + `latest/` mirror: EIN index (ADR 0050): one gzip JSON shard per four-digit EIN prefix with identity, NTEE and status columns, so the website can look an organization up by EIN in the browser. Built by `R/build_ein_index.R`, run via `R/run_ein_index.R`, rebuilt after every geocoded merge.
- `s3://nccsdata/lookups/bmf/{YYYY_MM}/{lookup_name}.csv`: vintage snapshot
- `s3://nccsdata/lookups/bmf/{YYYY_MM}/MANIFEST.json`: file list, row counts,
  column names, sha256, byte size
- `s3://nccsdata/lookups/bmf/latest/...`: mirror of the most recent vintage

The 17 published tables come from two on-disk sources, both of which feed
`lookup_ls` in `R/config.R` (the single source of truth):

| Source | Tables |
| --- | --- |
| `data/lookup/bmf_code_lookup.xlsx` (every sheet) | `status_code`, `asset_code`, `filing_requirement_code`, `income_code`, `pf_filing_requirement_code`, `ntee_code`, `ntee_common_code`, `ntee_code_major_group`, `parent_organization`, `subsection_classification_code`, `affiliation_code`, `organization_code`, `activity_code`, `deductibility_code`, `nteev2_subsector`, `foundation_code` |
| `data/lookup/ntee_legacy_5char_lookup.csv` | `ntee_legacy_5char` |

How it runs:

- As Phase 7 of `R/run_master_pipeline.R` (automatic when `ENABLE_S3_UPLOAD = TRUE`).
- Or standalone: `source("R/run_publish_lookups.R")`: supports
  `PUBLISH_DRY_RUN <- TRUE` and `PUBLISH_VINTAGE <- "YYYY_MM"`.

Implementation: `R/publish_lookups.R`. Idempotency is manifest-driven:
each file's sha256 is compared against the existing remote `MANIFEST.json`
and unchanged files are skipped (no `aws s3 sync`; all S3 traffic in this
repo uses `aws.s3::put_object` for consistency).

**Maintenance rule**: any edit to `data/lookup/bmf_code_lookup.xlsx` or
`data/lookup/ntee_legacy_5char_lookup.csv` requires re-running the publish
step (`source("R/run_publish_lookups.R")`) to refresh S3. Otherwise
downstream consumers will silently go stale against the new local copy.

**Downstream consumer**: the sibling `../nccsdata/` R package pulls these
via its own `data-raw/build_lookups.R` and bundles them as internal package
data. nccsdata does *not* import from this repo directly: S3 is the
contract surface.
