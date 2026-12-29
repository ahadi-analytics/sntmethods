#' MBG Indicator Pipeline
#'
#' Main orchestration function for processing DHS indicators through MBG
#' and generating outputs for SNT analysis.
#'
#' @name mbg_pipeline
#' @keywords internal
NULL


#' Run MBG Indicator Pipeline
#'
#' Orchestrates the full MBG processing pipeline for DHS indicators across
#' one or more surveys in AHADI's parquet archive. This is a multi-survey,
#' multi-indicator production workflow - it is **not** a general-purpose
#' wrapper around [fit_mbg_indicator()].
#'
#' See indicator-specific methodology files at
#' \url{https://github.com/ahadi-analytics/sntmethods/tree/master/inst/methods}
#'
#' Pipeline steps:
#' 1. Discovers available surveys
#' 2. Loads survey data
#' 3. Prepares cluster-level data for each indicator
#' 4. Runs MBG models (if enabled)
#' 5. Generates outputs (rasters, CSVs, maps)
#'
#' @section When to use this:
#'
#' Use `run_mbg_pipeline()` when:
#'
#' - You have a hive-partitioned DHS parquet archive laid out as documented
#'   in [dhs_read()] - the pipeline calls `dhs_read()` internally to discover
#'   and load surveys.
#' - You want to fit **many indicators across many surveys** end-to-end and
#'   have them returned as long-format tables stacked at `adm0` / `adm1` /
#'   `adm2`, with prediction rasters cached to disk.
#' - You have set up the optional INLA + `mbg` stack (see the
#'   [Get started](https://ahadi-analytics.github.io/sntmethods/articles/getting-started.html#mbg-dependencies-optional)
#'   vignette).
#'
#' @section When *not* to use this:
#'
#' Do **not** use `run_mbg_pipeline()` for ad-hoc, single-survey, or
#' single-indicator work. The pipeline assumes the parquet archive layout
#' from [dhs_read()] and is not designed to be pointed at one DHS file. For
#' those cases:
#'
#' - **One indicator, one survey, your own data.** Use
#'   [fit_mbg_indicator()] directly. It takes a cluster-level
#'   data.table (produced by [sntutils::read()] + a `prep_*_mbg()` helper, or
#'   built by hand) and runs a single INLA / MBG fit. No archive required.
#'
#'   ```r
#'   kr <- sntutils::read("TGKR81FL.DTA")
#'   ge <- sntutils::read("TGGE8AFL.dta")
#'   cl <- calc_pfpr_mbg(dhs_pr = kr, gps_data = ge)$pfpr_rdt_u5
#'   fit <- fit_mbg_indicator(input_data = cl, ...)
#'   ```
#'
#' - **Survey-weighted DHS indicators without spatial modelling.** Use the
#'   [`calc_*_dhs()`][calc_pfpr_dhs] family - they accept any data frame and
#'   need no parquet archive and no INLA stack.
#'
#' - **You only need one country, one survey, but want the pipeline shape.**
#'   Build a minimal one-survey parquet leaf following the directory layout
#'   in [dhs_read()] and then call `run_mbg_pipeline()` against it; this is
#'   usually only worth the setup if you plan to add more surveys later.
#'
#' @param country_iso3 Three-letter ISO country code (e.g., "bdi").
#' @param country_iso2 Two-letter DHS country code (e.g., "BU"). If NULL
#'   (default), derived automatically from `country_iso3` using the
#'   `countrycode` package.
#' @param adm0_sf sf object with country boundary.
#' @param adm1_sf sf object with ADM1 boundaries.
#' @param adm2_sf sf object with ADM2 boundaries.
#' @param adm3_sf sf object with ADM3 boundaries (optional). Required when
#'   `aggregation_level = "adm3"`. Should contain columns for adm3 names and
#'   parent adm2/adm1/adm0 linkages.
#' @param pop_raster Total population raster(s). Can be:
#'   \itemize{
#'     \item Named list with years as names and file paths as values:
#'       `list("2019" = "path/to/pop_2019.tif", "2020" = "path/to/pop_2020.tif")`
#'     \item Single file path (used for all years)
#'     \item Already-loaded SpatRaster object (used for all years)
#'   }
#' @param pop_raster_u5 Under-5 population raster(s) (optional). Same format as
#'   `pop_raster`. Used for indicators targeting children 0-59 months (PfPR,
#'   fever, CSB, ACT, antimalarial, anemia, U5MR, SMC, ITN use U5).
#'   If NULL, falls back to `pop_raster`.
#' @param pop_raster_1_2 Population raster for children 12-23 months (optional).
#'   Same format as `pop_raster`. Used for EPI (immunization) indicators.
#'   Falls back to `pop_raster_u5`, then `pop_raster` if NULL.
#' @param pop_raster_5_10 Population raster for ages 5-10 (optional). Same
#'   format as `pop_raster`. Used for `use_itn_5_10`. Falls back to
#'   `pop_raster` if NULL.
#' @param pop_raster_10_20 Population raster for ages 10-20 (optional). Same
#'   format as `pop_raster`. Used for `use_itn_10_20`. Falls back to
#'   `pop_raster` if NULL.
#' @param pop_raster_20plus Population raster for ages 20+ (optional). Same
#'   format as `pop_raster`. Used for `use_itn_20plus`. Falls back to
#'   `pop_raster` if NULL.
#' @param pop_raster_wra Women of reproductive age (15-49) population raster
#'   (optional). Same format as `pop_raster`. Used for ANC, IPTp, and ITN
#'   use among pregnant women. Falls back to `pop_raster` if NULL.
#' @param path_dhs_parquet Path to DHS parquet archive.
#' @param table_out_path Output directory for tables (CSV, XLSX).
#' @param raster_out_path Output directory for prediction rasters.
#' @param intermediate_out_path Output directory for cached intermediate outputs
#'   (aggregation tables, ID rasters).
#' @param survey_year Survey year(s) to process. Can be:
#'   \itemize{
#'     \item NULL: Process ALL available surveys with GPS data
#'     \item Single integer: Process only that year (e.g., 2016)
#'     \item Integer vector: Process specific years (e.g., c(2012, 2016))
#'   }
#' @param min_year Minimum survey year to include. Surveys before this year
#'   will be excluded. Useful for filtering out older surveys that may lack
#'   key indicators. Default: NULL (no minimum).
#' @param survey_type Survey type(s) to process. Can be:
#'   \itemize{
#'     \item NULL (default): Auto-detect all available survey types (DHS, MIS, etc.)
#'     \item Single string: Process only that type (e.g., "DHS")
#'     \item Character vector: Process specific types (e.g., c("DHS", "MIS"))
#'   }
#' @param indicators Character vector of indicator categories to process:
#'   \itemize{
#'     \item "pfpr": Parasite prevalence
#'     \item "itn": ITN ownership/access/use
#'     \item "irs": IRS coverage
#'     \item "anc": ANC attendance
#'     \item "csb": Care-seeking behavior
#'     \item "act": ACT treatment (case management)
#'     \item "anemia": Anemia prevalence
#'     \item "iptp": IPTp doses
#'     \item "epi": EPI vaccination
#'     \item "u5mr": Under-5 mortality
#'     \item "smc": SMC receipt
#'     \item "fever": Fever prevalence (U5)
#'     \item "antimalarial": Any antimalarial treatment (febrile U5)
#'     \item "wealth": Wealth quintile distribution (proportion in poorest/richest)
#'     \item "pop_structure": Resident population age structure (proportion
#'       under 5 and 5+)
#'     \item "eff_cm": Effective coverage of case management (derived;
#'       auto-adds "csb" and "act" as dependencies)
#'   }
#' @param aggregation_level Primary aggregation level for MBG outputs. One of:
#'   \itemize{
#'     \item "adm2": Aggregate to ADM2 level (default)
#'     \item "adm3": Aggregate to ADM3 level (requires `adm3_sf`)
#'   }
#' @param run_mbg Logical. If TRUE, runs MBG models. Default: TRUE.
#' @param save_rasters Logical. If TRUE, saves output rasters. Default: TRUE.
#' @param save_cluster_points Logical. If TRUE (default), saves the
#'   coordinate-level (cluster-point) datasets produced by
#'   `calc_*_mbg()` to disk in addition to the aggregated admin-level
#'   outputs. Set to FALSE to skip saving cluster-point files.
#' @param cluster_points_out_path Output directory for cluster-point
#'   (coordinate-level) datasets. If NULL (default), falls back to
#'   `table_out_path`. Use this to keep the per-cluster point files in a
#'   separate location from the combined admin-level outputs.
#' @param cache Logical. If TRUE (default), reuses cached intermediate outputs
#'   (aggregation tables, ID rasters) when available. Set to FALSE to force
#'   regeneration of all intermediate outputs.
#' @param csb_priority_method Character, one of "all" (default), "first",
#'   "public", or "private". Controls how overlapping care-seeking records
#'   are resolved in the CSB (and wealth-stratified CSB) indicators so each
#'   individual is assigned to at most one sector:
#'   \itemize{
#'     \item "all": Keep WHO methodology; overlaps allowed (csb_public and
#'       csb_private can both be 1 for the same child).
#'     \item "first": Take the first recurring h32 source visited per child
#'       (alphabetical h32 order: h32a, h32b, ..., h32x). Mutually exclusive.
#'     \item "public": Public-sector priority - if any public/CHW care,
#'       classify as public; otherwise private if any private; otherwise none.
#'     \item "private": Private-sector priority - if any private care,
#'       classify as private; otherwise public if any public; otherwise none.
#'   }
#'   With non-"all" values, csb_public + csb_private + csb_none sums to 100%.
#' @param custom_csb_indicator Optional named list defining a user-specified,
#'   mutually-exclusive care-seeking partition fitted in addition to the
#'   built-in CSB family. When supplied, three derived indicators are
#'   produced: \code{<name>_dhis} (sought care at any user-listed DHIS
#'   source), \code{<name>_nondhis} (sought care at any user-listed
#'   non-DHIS source and not at any DHIS source), and \code{<name>_untreat}
#'   (did not seek care at any user-listed source). The list must have
#'   four character fields:
#'   \itemize{
#'     \item \code{name}: A short alphanumeric prefix used to build the
#'       three derived indicator codes (e.g. \code{"foo"} -> \code{foo_dhis},
#'       \code{foo_nondhis}, \code{foo_untreat}).
#'     \item \code{dhis_locs}: Character vector of h32 entries that map to
#'       the DHIS bucket. Each entry may be either an h32 variable name
#'       (e.g. \code{"h32a"}) or a haven label string (case-insensitive).
#'       The two styles can be mixed in the same vector; variable-name
#'       matches take precedence over label matches when an h32 column
#'       is referenced both ways.
#'     \item \code{nondhis_locs}: Character vector for the non-DHIS bucket
#'       (same dual-style semantics as \code{dhis_locs}).
#'     \item \code{untreat_locs}: Character vector for the untreated bucket
#'       (same dual-style semantics as \code{dhis_locs}).
#'   }
#'   When \code{custom_csb_indicator} is supplied, the partition is
#'   activated automatically: the \code{name} is added to
#'   \code{indicators} unless it (or one of the three derived codes) is
#'   already listed. The custom triple is always mutually exclusive at
#'   the child level (priority dhis > nondhis > untreat); admin-level
#'   estimates are rescaled to sum to 100% per admin unit.
#'   Default: NULL (disabled).
#' @param verbose Logical. If TRUE, prints detailed progress. Default: TRUE.
#' @param debug Logical. If TRUE, prints additional
#'   diagnostic messages for troubleshooting.
#'   Default: FALSE.
#' @param population_weighted Logical. If TRUE (default), each admin unit's
#'   estimate is the mean of its pixels weighted by the indicator's population
#'   raster, as in [fit_mbg_indicator()]. If FALSE, every pixel counts equally,
#'   as in versions before this argument was added. Units without any population
#'   always use the unweighted mean. Regional and national estimates weight
#'   their admin units by population in both cases.
#' @return A list containing:
#'   \itemize{
#'     \item final_dataset: Named list with `adm0`, `adm1`, and `adm2` (or `adm3`)
#'       tibbles in long format. Each tibble has standard columns: survey_id, iso3,
#'       iso2, survey_type, survey_year, adm0, adm1, adm2, type, geo_source,
#'       point, ci_l, ci_u, numerator, denominator,
#'       survey_numerator, survey_denominator, n_survey_clusters,
#'       indicator, indicator_code, numerator_description,
#'       denominator_description.
#'     \item mbg_estimates: MBG predictions at the specified aggregation level
#'       (if MBG was run)
#'     \item cluster_data: Raw cluster-level data
#'     \item raster_paths: Paths to saved rasters
#'     \item survey_metadata: Survey collection dates and metadata
#'   }
#'
#' @examples
#' \dontrun{
#' results <- run_mbg_pipeline(
#'   country_iso3 = "bdi",
#'   adm0_sf = adm0,
#'   adm1_sf = adm1,
#'   adm2_sf = adm2,
#'   pop_raster = list("2016" = "/path/to/bdi_ppp_2016.tif"),
#'   path_dhs_parquet = "path/to/parquet",
#'   table_out_path = "path/to/output/tables",
#'   raster_out_path = "path/to/output/rasters",
#'   intermediate_out_path = "path/to/output/intermediate",
#'   survey_year = 2016,
#'   indicators = c("pfpr", "itn", "csb"),
#'   cache = TRUE
#' )
#' }
#'
#' @export
run_mbg_pipeline <- function(
  country_iso3,
  adm0_sf,
  adm1_sf,
  adm2_sf,
  adm3_sf = NULL,
  pop_raster,
  path_dhs_parquet,
  table_out_path,
  raster_out_path,
  intermediate_out_path,
  pop_raster_u5 = NULL,
  pop_raster_1_2 = NULL,
  pop_raster_5_10 = NULL,
  pop_raster_10_20 = NULL,
  pop_raster_20plus = NULL,
  pop_raster_wra = NULL,
  country_iso2 = NULL,
  survey_year = NULL,
  min_year = "2005",
  survey_type = NULL,
  indicators = c(
    "pfpr", "itn", "irs", "anc", "csb", "anemia", "iptp",
    "epi", "fever", "antimalarial"
  ),
  aggregation_level = c("adm2", "adm3"),
  run_mbg = TRUE,
  save_rasters = TRUE,
  save_cluster_points = TRUE,
  cluster_points_out_path = NULL,
  cache = TRUE,
  csb_priority_method = c("all", "first", "public", "private"),
  custom_csb_indicator = NULL,
  on_unresolved_type = c("ask", "skip", "abort"),
  verbose = TRUE,
  debug = FALSE,
  population_weighted = TRUE
) {

  csb_priority_method <- match.arg(csb_priority_method)
  on_unresolved_type <- match.arg(on_unresolved_type)

  cli::cli_alert_info(
    "CSB priority method: {.val {csb_priority_method}}{if (csb_priority_method == 'all') ' (overlaps allowed; csb_public + csb_private + csb_none may exceed 100%)' else ' (mutually exclusive; csb_public + csb_private + csb_none sums to 100%)'}"
  )

  # ---- Validate custom_csb_indicator (optional user-defined partition) ----
  if (!is.null(custom_csb_indicator)) {
    custom_csb_indicator <- .validate_custom_csb_indicator_spec(
      custom_csb_indicator
    )
    custom_codes <- .custom_csb_indicator_names(custom_csb_indicator)
    cli::cli_alert_info(
      paste0(
        "Custom CSB partition active: prefix {.val {custom_csb_indicator$name}} -> ",
        "{.val {custom_codes}}"
      )
    )
  }

  # Fail fast on always-required dependencies (spatial stack + glue/arrow
  # used throughout the pipeline). countrycode is technically only needed
  # for iso3/iso2 derivation but is so widely used here it is required up
  # front rather than discovered mid-run.
  .check_spatial_pkg("sf", "run_mbg_pipeline")
  .check_spatial_pkg("terra", "run_mbg_pipeline")
  .check_spatial_pkg("fs", "run_mbg_pipeline")
  .check_pkg(
    c("countrycode", "glue", "arrow", "data.table", "tibble", "qs2"),
    reason = "always-needed support packages for `run_mbg_pipeline()`"
  )

  # Soft pre-check on MBG modeling deps -- pipeline can still be used in
  # data-prep-only mode (run_mbg = FALSE), but warn now so the user knows
  # before they wait for the rest of the run.
  mbg_deps_missing <- setdiff(
    c("mbg", "INLA", "fmesher", "MatrixModels", "sn"),
    rownames(utils::installed.packages())
  )
  if (length(mbg_deps_missing) > 0) {
    cli::cli_warn(c(
      "MBG dependencies not installed: {.pkg {mbg_deps_missing}}",
      "i" = "MBG modeling will not be available until these are installed",
      "i" = "Install INLA dependencies first:",
      " " = "{.code install.packages(c('fmesher', 'MatrixModels'))}",
      "i" = "Then install INLA:",
      " " = "{.code install.packages('INLA', repos = c(INLA = 'https://inla.r-inla-download.org/R/stable'), dep = TRUE)}",
      "i" = "Then install mbg:",
      " " = "{.code devtools::install_github('ihmeuw/mbg')}"
    ))
  }

  # Validate aggregation_level
  aggregation_level <- match.arg(aggregation_level)

  # Validate ADM3 is provided when aggregation_level is "adm3"
  if (aggregation_level == "adm3" && is.null(adm3_sf)) {
    cli::cli_abort(c(
      "{.arg adm3_sf} is required when {.arg aggregation_level} is 'adm3'",
      "i" = "Either provide adm3_sf or set aggregation_level = 'adm2'"
    ))
  }

  # Hard fail when run_mbg = TRUE: all modeling deps must be installed.
  if (isTRUE(run_mbg)) {
    .check_pkg(
      c("fmesher", "MatrixModels", "INLA", "mbg", "sn"),
      reason = "when `run_mbg = TRUE` in `run_mbg_pipeline()` (set `run_mbg = FALSE` to skip MBG modeling)"
    )
  }

  # ---- Input Validation ----

  # Validate indicator names against known codes.
  # Category-level entries dispatch to calc_*_mbg() which computes all
  # sub-indicators for that family. Individual indicator codes (from
  # _conditions() / _mbg_dictionary()) are also accepted and dispatch
  # to the same calc function via switch fall-through.
  valid_indicators <- .valid_mbg_indicators(
    custom_csb_indicator = custom_csb_indicator
  )
  invalid_indicators <- setdiff(indicators, valid_indicators)
  if (length(invalid_indicators) > 0) {
    cli::cli_abort(c(
      "Invalid indicator(s): {.val {invalid_indicators}}",
      "i" = "Valid indicators: {.val {valid_indicators}}"
    ))
  }

  # Expand derived indicators to include their dependencies
  eff_cm_pairs <- eval(formals(.compute_derived_rasters)$derived_pairs)
  eff_cm_indicators <- c("eff_cm", names(eff_cm_pairs))
  if (any(eff_cm_indicators %in% indicators)) {
    # Ensure "eff_cm" is present so derived raster computation runs
    if (!"eff_cm" %in% indicators) {
      indicators <- c(indicators, "eff_cm")
    }
    deps <- c("csb", "act")
    new_deps <- setdiff(deps, indicators)
    if (length(new_deps) > 0) {
      cli::cli_alert_info(
        "Adding {.val {new_deps}} (required by effective case management)"
      )
      indicators <- unique(c(indicators, new_deps))
    }
  }

  # ---- Auto-activate custom CSB partition ----
  #
  # If the user supplied `custom_csb_indicator` but did not list either
  # the meta name (e.g. "csb_eff") or any of the three derived sub-codes
  # (`<name>_dhis`, `<name>_nondhis`, `<name>_untreat`) in `indicators`,
  # the per-survey loop never iterates over the custom partition and the
  # derived indicators silently disappear from cluster data, MBG
  # estimates, rasters and Excel output. Auto-prepend the meta name so
  # the partition is always exercised when the spec is supplied. Mirrors
  # the eff_cm dependency expansion above.
  indicators <- .activate_custom_csb_indicators(
    indicators, custom_csb_indicator
  )

  # Validate DHS parquet path exists
  if (!fs::dir_exists(path_dhs_parquet)) {
    cli::cli_abort(c(
      "DHS parquet path does not exist",
      "x" = "Path not found: {.path {path_dhs_parquet}}",
      "i" = "Check that the path is correct and accessible"
    ))
  }

  # Validate shapefile inputs are sf objects
  if (!inherits(adm0_sf, "sf")) {
    cli::cli_abort("{.arg adm0_sf} must be an sf object, not {.cls {class(adm0_sf)}}")
  }
  if (!inherits(adm1_sf, "sf")) {
    cli::cli_abort("{.arg adm1_sf} must be an sf object, not {.cls {class(adm1_sf)}}")
  }
  if (!inherits(adm2_sf, "sf")) {
    cli::cli_abort("{.arg adm2_sf} must be an sf object, not {.cls {class(adm2_sf)}}")
  }
  if (!is.null(adm3_sf) && !inherits(adm3_sf, "sf")) {
    cli::cli_abort("{.arg adm3_sf} must be an sf object, not {.cls {class(adm3_sf)}}")
  }

  # Validate population raster paths exist (if run_mbg = TRUE)
  if (isTRUE(run_mbg)) {
    .validate_raster_paths(pop_raster, country_iso3, "pop_raster")
    if (!is.null(pop_raster_u5)) {
      .validate_raster_paths(pop_raster_u5, country_iso3, "pop_raster_u5")
    }
    if (!is.null(pop_raster_1_2)) {
      .validate_raster_paths(pop_raster_1_2, country_iso3, "pop_raster_1_2")
    }
    if (!is.null(pop_raster_5_10)) {
      .validate_raster_paths(pop_raster_5_10, country_iso3, "pop_raster_5_10")
    }
    if (!is.null(pop_raster_10_20)) {
      .validate_raster_paths(pop_raster_10_20, country_iso3, "pop_raster_10_20")
    }
    if (!is.null(pop_raster_20plus)) {
      .validate_raster_paths(pop_raster_20plus, country_iso3, "pop_raster_20plus")
    }
    if (!is.null(pop_raster_wra)) {
      .validate_raster_paths(pop_raster_wra, country_iso3, "pop_raster_wra")
    }
  }

  # Resolve cluster-point output path (defaults to table_out_path when NULL
  # or empty) so callers can keep coordinate-level files separate from the
  # combined admin-level outputs.
  if (is.null(cluster_points_out_path) || cluster_points_out_path == "") {
    cluster_points_out_path <- table_out_path
  }

  # Validate/create output directories
  output_paths <- c(
    table_out_path, raster_out_path, intermediate_out_path,
    cluster_points_out_path
  )
  output_paths <- output_paths[!is.null(output_paths) & output_paths != ""]
  output_paths <- unique(output_paths)
  for (out_path in output_paths) {
    tryCatch({
      fs::dir_create(out_path, recurse = TRUE)
    }, error = function(e) {
      cli::cli_abort(c(
        "Cannot create output directory",
        "x" = "Path: {.path {out_path}}",
        "i" = "Error: {e$message}"
      ))
    })
  }

  # ---- Setup ----

  cli::cli_h1("MBG Indicator Pipeline: {toupper(country_iso3)}")
  cli::cli_alert_info("Aggregation level: {.val {aggregation_level}}")

  # Derive DHS country code from ISO3 if not provided
  if (is.null(country_iso2)) {
    country_iso2 <- .get_dhs_country_code(country_iso3)
    cli::cli_alert_info(
      "Derived DHS code: {.val {country_iso2}} from {.val {country_iso3}}"
    )
  }

  # Store output paths
  output_dirs <- list(
    tables = table_out_path,
    rasters = raster_out_path,
    intermediate = intermediate_out_path,
    cluster_points = cluster_points_out_path
  )

  # Debug: Show configured output paths
  if (isTRUE(debug)) {
    cli::cli_h3("Debug: Output Paths")
    cli::cli_alert_info("Tables: {.file {output_dirs$tables}}")
    cli::cli_alert_info("Rasters: {.file {output_dirs$rasters}}")
    cli::cli_alert_info("Intermediate: {.file {output_dirs$intermediate}}")
    cli::cli_alert_info("Cluster points: {.file {output_dirs$cluster_points}}")
  }

  # Validate required output paths
  if (is.null(intermediate_out_path) || intermediate_out_path == "") {
    cli::cli_abort(c(
      "{.arg intermediate_out_path} is required but not set",
      "i" = "Provide a path for intermediate outputs (ID rasters, aggregation tables)"
    ))
  }

  results <- list(
    final_dataset = NULL,
    adm1_estimates = list(),
    mbg_estimates = list(),
    cluster_data = list(),
    raster_paths = list(),
    survey_metadata = list(),
    skipped_indicators = list(),  # Track skipped indicators per year
    survey_audit = list()         # Data sufficiency per survey (C6)
  )

  # ---- Find surveys by indexing the archive ----

  cli::cli_h2("Discovering available surveys")

  survey_index <- tryCatch(
    dhs_archive_surveys(
      path = path_dhs_parquet,
      country_code = country_iso2,
      file_type = "GE"
    ),
    error = function(e) {
      cli::cli_abort(c(
        "Could not index the DHS parquet archive for GPS data",
        "i" = "Error: {conditionMessage(e)}"
      ))
    }
  )

  if (is.null(survey_index) || nrow(survey_index) == 0) {
    cli::cli_abort("No surveys with GPS data found for {country_iso2}")
  }

  unresolved <- survey_index |>
    dplyr::filter(.data$type_source == "unresolved")

  available_surveys <- survey_index |>
    dplyr::filter(.data$type_source != "unresolved") |>
    dplyr::select("DHSYEAR", "survey_type", "type_source", "n_rows") |>
    dplyr::distinct() |>
    dplyr::arrange(.data$DHSYEAR, .data$survey_type)

  # ---- Gate on surveys whose type could not be resolved ----

  if (nrow(unresolved) > 0) {
    unresolved_str <- paste(
      paste0(
        "year ", unresolved$DHSYEAR,
        " (", unresolved$n_rows, " GPS rows",
        ", filed as survey_year=", unresolved$survey_year_path, ")"
      ),
      collapse = "; "
    )

    cli::cli_alert_danger(
      "{nrow(unresolved)} survey/surveys have no resolvable survey_type:"
    )
    cli::cli_ul(paste0(
      "year ", unresolved$DHSYEAR,
      " - ", unresolved$n_rows, " GPS rows, survey_id ",
      ifelse(nzchar(unresolved$survey_id), unresolved$survey_id, "unknown")
    ))
    cli::cli_alert_info(
      paste(
        "Survey type was not found in the survey_type= partition, the",
        "in-file survey_type column, or a SurveyID field. These surveys",
        "cannot be matched to their PR/HR/KR/IR recodes and will be",
        "skipped. Fix by re-ingesting with survey_type as an in-file",
        "column."
      )
    )

    if (identical(on_unresolved_type, "abort")) {
      cli::cli_abort("Aborting: unresolved survey types ({unresolved_str}).")
    }

    if (identical(on_unresolved_type, "ask")) {
      proceed <- .dhs_confirm(
        "Skip these surveys and continue with the rest?",
        default = TRUE
      )
      if (!isTRUE(proceed)) {
        cli::cli_abort("Aborted by user at the survey-discovery gate.")
      }
    }

    cli::cli_alert_warning(
      "Skipping {nrow(unresolved)} survey/surveys with unresolved type."
    )
  }

  if (nrow(available_surveys) == 0) {
    cli::cli_abort(
      "No surveys with a resolvable survey_type for {country_iso2}"
    )
  }

  # Report how each label was arrived at, so a run is auditable.
  avail_str <- paste(
    paste0(available_surveys$survey_type, " ", available_surveys$DHSYEAR),
    collapse = ", "
  )

  cli::cli_alert_success(
    "Found GPS data for {nrow(available_surveys)} survey(s): {avail_str}"
  )

  by_source <- table(available_surveys$type_source)
  source_str <- paste(
    names(by_source), by_source,
    sep = " x", collapse = ", "
  )
  cli::cli_alert_info("survey_type resolved from: {source_str}")

  # Filter by survey_year if specified
  if (!is.null(survey_year)) {
    requested_years <- as.integer(survey_year)
    missing_years <- setdiff(requested_years, available_surveys$DHSYEAR)
    if (length(missing_years) > 0) {
      missing_str <- paste(missing_years, collapse = ", ")
      cli::cli_abort(c(
        "Requested survey year(s) not found with GPS data: {missing_str}",
        "i" = "Available surveys: {avail_str}"
      ))
    }
    available_surveys <- available_surveys |>
      dplyr::filter(DHSYEAR %in% requested_years)
  }

  # Filter by survey_type if specified (non-NULL)
  if (!is.null(survey_type)) {
    available_surveys <- available_surveys |>
      dplyr::filter(survey_type %in% .env$survey_type)
    if (nrow(available_surveys) == 0) {
      cli::cli_abort(c(
        "No surveys found matching survey_type: {paste(survey_type, collapse = ', ')}",
        "i" = "Available surveys: {avail_str}"
      ))
    }
  }

  surveys_to_process <- available_surveys

  # Apply min_year filter if specified
  if (!is.null(min_year)) {
    min_year <- as.integer(min_year)
    excluded <- surveys_to_process |>
      dplyr::filter(DHSYEAR < min_year)

    if (nrow(excluded) > 0) {
      excl_str <- paste(
        apply(excluded, 1, function(r) paste0(r["survey_type"], " ", r["DHSYEAR"])),
        collapse = ", "
      )
      cli::cli_alert_info(
        "Excluding {nrow(excluded)} survey(s) before {min_year}: {excl_str}"
      )
    }

    surveys_to_process <- surveys_to_process |>
      dplyr::filter(DHSYEAR >= min_year)

    if (nrow(surveys_to_process) == 0) {
      cli::cli_abort(c(
        "No surveys remaining after applying min_year filter ({min_year})",
        "i" = "Available surveys: {avail_str}"
      ))
    }
  }

  years_to_process <- sort(unique(surveys_to_process$DHSYEAR))

  process_str <- paste(
    apply(surveys_to_process, 1, function(r) paste0(r["survey_type"], " ", r["DHSYEAR"])),
    collapse = ", "
  )
  cli::cli_alert_info(
    "Processing {nrow(surveys_to_process)} survey(s): {process_str}"
  )

  # Determine which DHS file types we need based on requested indicators.
  # Individual indicator codes (e.g. "use_itn", "pfpr_rdt_u5") are resolved
  # via .mbg_indicator_meta() which derives file types from the recode field.
  # Category shorthand names (e.g. "itn", "pfpr") are not in the dictionary
  # so they use a static map. Note: u5mr uses BR in the pipeline but the
  # dictionary says KR, so the category map is authoritative for categories.
  file_types_needed <- .compute_file_types_needed(
    indicators           = indicators,
    custom_csb_indicator = custom_csb_indicator
  )

  types_str <- paste(file_types_needed, collapse = ", ")
  cli::cli_alert_info("Required file types: {types_str}")

  # Store metadata
  results$survey_metadata$country <- country_iso2
  results$survey_metadata$country_iso3 <- country_iso3
  results$survey_metadata$surveys_processed <- surveys_to_process
  results$survey_metadata$years_processed <- years_to_process
  results$survey_metadata$available_surveys <- available_surveys

  # ---- Process each survey year ----

  all_survey_results <- list()

  for (i in seq_len(nrow(surveys_to_process))) {
    current_year <- surveys_to_process$DHSYEAR[i]
    current_survey_type <- surveys_to_process$survey_type[i]
    survey_key <- paste(tolower(current_survey_type), current_year, sep = "_")

    cli::cli_h2("Survey {i}/{nrow(surveys_to_process)}: {current_survey_type} {current_year}")

    # ---- Load survey data for this survey using dhs_read() ----

    survey_data <- list()
    load_errors <- character()

    for (ft in file_types_needed) {
      tryCatch({
        ft_data <- dhs_read(
          path = path_dhs_parquet,
          file_type = ft,
          survey_type = current_survey_type,
          country_code = country_iso2,
          survey_year = current_year,
          verbose = FALSE
        )
        if (!is.null(ft_data) && nrow(ft_data) > 0) {
          survey_data[[ft]] <- ft_data
        }
      }, error = function(e) {
        load_errors <<- c(load_errors, ft)
        cli::cli_alert_warning("Could not load {ft}: {e$message}")
      })
    }

    if (length(survey_data) == 0) {
      cli::cli_alert_danger("No data could be loaded for {current_year}")
      cli::cli_alert_warning("Skipping year {current_year} due to load failure")
      next
    }

    # Single-line summary of loaded data
    loaded_parts <- vapply(names(survey_data), function(ft) {
      paste0(ft, " (", format(nrow(survey_data[[ft]]), big.mark = ","), ")")
    }, character(1))
    cli::cli_alert_success(
      "Loaded {current_survey_type} {current_year}: {paste(loaded_parts, collapse = ', ')}"
    )

    # ---- Load population rasters ----

    # Load total population raster for this year
    pop_rast <- tryCatch({
      .load_raster_for_year(pop_raster, current_year, "total population",
                            verbose = FALSE)
    }, error = function(e) {
      cli::cli_alert_warning(
        "Could not load total population raster: {e$message}"
      )
      NULL
    })

    # Load age-specific population rasters for this year (if provided)
    .load_optional_raster <- function(raster_input, label) {
      if (is.null(raster_input)) return(NULL)
      tryCatch({
        .load_raster_for_year(raster_input, current_year, label,
                              verbose = FALSE)
      }, error = function(e) {
        cli::cli_alert_warning("Could not load {label} raster: {e$message}")
        NULL
      })
    }

    pop_rast_u5     <- .load_optional_raster(pop_raster_u5,     "u5 population")
    pop_rast_1_2    <- .load_optional_raster(pop_raster_1_2,    "1-2y population")
    pop_rast_5_10   <- .load_optional_raster(pop_raster_5_10,   "5-10 population")
    pop_rast_10_20  <- .load_optional_raster(pop_raster_10_20,  "10-20 population")
    pop_rast_20plus <- .load_optional_raster(pop_raster_20plus, "20+ population")
    pop_rast_wra    <- .load_optional_raster(pop_raster_wra,    "WRA population")

    # Single-line summary of loaded rasters
    raster_labels <- c("all_ages" = "pop_rast", "u5y" = "pop_rast_u5",
                       "1-2y" = "pop_rast_1_2",
                       "5-10y" = "pop_rast_5_10", "10-20y" = "pop_rast_10_20",
                       "20y+" = "pop_rast_20plus", "WRA" = "pop_rast_wra")
    loaded_rasters <- character()
    for (rl in names(raster_labels)) {
      if (!is.null(get(raster_labels[[rl]]))) loaded_rasters <- c(loaded_rasters, rl)
    }
    if (length(loaded_rasters) > 0) {
      cli::cli_alert_success(
        "Loaded {length(loaded_rasters)} population raster(s) ({current_year}): {paste(loaded_rasters, collapse = ', ')}"
      )
    }

    # Abort if run_mbg = TRUE but population raster is missing
    if (isTRUE(run_mbg) && is.null(pop_rast)) {
      cli::cli_abort(c(
        "Population raster is required when {.arg run_mbg = TRUE}",
        "x" = "Could not load population raster for year {current_year}",
        "i" = "Check that {.arg pop_raster} paths exist and use correct country code",
        "i" = "Or set {.arg run_mbg = FALSE} to skip MBG modeling"
      ))
    }

    # ---- Align CRS ----

    if (!is.null(pop_rast)) {
      crs_master <- terra::crs(pop_rast)
      adm0_aligned <- sf::st_transform(adm0_sf, crs_master)
      adm1_aligned <- sf::st_transform(adm1_sf, crs_master)
      adm2_aligned <- sf::st_transform(adm2_sf, crs_master)
      if (!is.null(adm3_sf)) {
        adm3_aligned <- sf::st_transform(adm3_sf, crs_master)
      } else {
        adm3_aligned <- NULL
      }
    } else {
      # Use a default CRS if no population raster
      adm0_aligned <- adm0_sf
      adm1_aligned <- adm1_sf
      adm2_aligned <- adm2_sf
      adm3_aligned <- adm3_sf
    }

    # ---- Process indicators for this year ----

    gps_data <- survey_data$GE

    # Validate GPS data is available
    if (is.null(gps_data) || nrow(gps_data) == 0) {
      cli::cli_alert_danger(
        "GPS data (GE file) not loaded or empty for {current_year}"
      )
      cli::cli_alert_warning("Skipping year {current_year} - GPS data required")
      next
    }

    # Extract interview month per cluster for survey timing metadata
    # Suppress info messages unless in debug mode
    .run_prep <- function() {
      gps_clean_for_month <- .prepare_gps_data(gps_data)
      cluster_interview_months <- .extract_cluster_interview_month(
        survey_data = survey_data,
        gps_clean = gps_clean_for_month
      )
      list(gps = gps_clean_for_month, months = cluster_interview_months)
    }
    prep_result <- if (isTRUE(debug)) {
      .run_prep()
    } else {
      suppressMessages(
        withCallingHandlers(
          .run_prep(),
          message = function(m) {
            if (inherits(m, "cliMessage")) invokeRestart("muffleMessage")
          }
        )
      )
    }
    gps_clean_for_month <- prep_result$gps
    cluster_interview_months <- prep_result$months

    year_results <- list(
      cluster_data = list(),
      mbg_estimates = list(),
      mbg_draws = list(),
      raster_paths = list()
    )

    # Track skipped indicators for this year
    skipped_indicators <- list()
    processed_indicators <- character()

    # Derived indicators are computed after primary processing
    # Pull output names dynamically from .compute_derived_rasters() defaults
    default_pairs <- eval(formals(.compute_derived_rasters)$derived_pairs)
    derived_indicators <- c("eff_cm", names(default_pairs))
    primary_indicators <- setdiff(indicators, derived_indicators)

    cat("\n\n")  # visual gap before progress bar

    # Pre-compute expected sub-indicator total for progress bar
    expected_total <- sum(vapply(
      primary_indicators,
      function(cat) .expected_sub_count(cat, custom_csb_indicator),
      integer(1)
    ))
    sub_count <- 0L
    ind_category <- primary_indicators[1]  # initialise for format string

    pb_label <- ""
    ind_pb <- cli::cli_progress_bar(
      total = expected_total,
      format = "{cli::pb_bar} Indicator {cli::pb_current}/{cli::pb_total} | {pb_label}",
      clear = TRUE
    )
    cli::cli_progress_update(id = ind_pb, set = 0, force = TRUE)

    for (ind_category in primary_indicators) {
      # Render bar immediately to show current category
      pb_label <- ind_category
      cli::cli_progress_update(
        id = ind_pb, set = min(sub_count, expected_total), force = TRUE
      )

      # Skip if already computed by a prior cascade (e.g. csb_any triggers
      # all csb_* indicators, so csb_public doesn't need a second run)
      if (ind_category %in% processed_indicators) {
        # Advance bar by expected count for this (already-done) category
        sub_count <- sub_count + .expected_sub_count(
          ind_category, custom_csb_indicator
        )
        cli::cli_progress_update(
          id = ind_pb, set = min(sub_count, expected_total), force = TRUE
        )
        next
      }

      # Track how many sub-indicators the callback advances
      cb_count <- 0L

      tryCatch({
        # Suppress verbose calc function output unless in debug mode;
        # the progress bar already shows which indicator is running
        .run_indicator <- function() {
          .process_indicator_category(
            category = ind_category,
            survey_data = survey_data,
            gps_data = gps_data,
            adm0_sf = adm0_aligned,
            adm1_sf = adm1_aligned,
            adm2_sf = adm2_aligned,
            adm3_sf = adm3_aligned,
            pop_rast = pop_rast,
            pop_rast_u5 = pop_rast_u5,
            pop_rast_1_2 = pop_rast_1_2,
            pop_rast_5_10 = pop_rast_5_10,
            pop_rast_10_20 = pop_rast_10_20,
            pop_rast_20plus = pop_rast_20plus,
            pop_rast_wra = pop_rast_wra,
            output_dirs = output_dirs,
            country_iso3 = country_iso3,
            survey_year = current_year,
            survey_type = current_survey_type,
            aggregation_level = aggregation_level,
            run_mbg = run_mbg,
            save_rasters = save_rasters,
            cache = cache,
            csb_priority_method = csb_priority_method,
            custom_csb_indicator = custom_csb_indicator,
            verbose = verbose,
            debug = debug,
            population_weighted = population_weighted,
            progress_callback = function(ind_name) {
              sub_count <<- sub_count + 1L
              cb_count <<- cb_count + 1L
              pb_label <<- ind_name
              # Use cat() to bypass suppressMessages wrapper
              # Clamp to expected_total to prevent progress bar overflow
              display_count <- min(sub_count, expected_total)
              pct <- display_count / expected_total
              n_filled <- round(pct * 30)
              bar <- paste0(
                strrep("\u25a0", n_filled),
                strrep(" ", 30 - n_filled)
              )
              cat(sprintf(
                "\r%s Indicator %d/%d | %s",
                bar, display_count, expected_total, ind_name
              ))
            }
          )
        }
        ind_results <- if (isTRUE(debug)) {
          .run_indicator()
        } else {
          suppressMessages(
            withCallingHandlers(
              .run_indicator(),
              message = function(m) {
                # Suppress cli messages (which use message())
                if (inherits(m, "cliMessage")) invokeRestart("muffleMessage")
              }
            )
          )
        }

        # If callback didn't fire (MBG disabled or category skipped/empty),
        # advance bar by produced count so it doesn't stall
        if (cb_count == 0L) {
          n_produced <- max(length(ind_results$cluster_data), 1L)
          sub_count <- sub_count + n_produced
          cli::cli_progress_update(
            id = ind_pb, set = min(sub_count, expected_total), force = TRUE
          )
        }

        # Check if indicator was skipped
        if (!is.null(ind_results$skipped)) {
          skipped_indicators[[ind_category]] <- ind_results$skipped
        } else if (length(ind_results$cluster_data) > 0) {
          processed_indicators <- c(processed_indicators, names(ind_results$cluster_data))
        }

        # Store results for this indicator
        for (name in names(ind_results$cluster_data)) {
          year_results$cluster_data[[name]] <- ind_results$cluster_data[[name]]
        }

        for (name in names(ind_results$mbg_estimates)) {
          mbg_est <- ind_results$mbg_estimates[[name]]
          year_results$mbg_estimates[[name]] <- mbg_est
          year_results$mbg_draws[[name]] <- ind_results$mbg_draws[[name]]
        }

        for (name in names(ind_results$raster_paths)) {
          year_results$raster_paths[[name]] <- ind_results$raster_paths[[name]]
        }

      }, error = function(e) {
        skipped_indicators[[ind_category]] <- glue::glue("Error: {e$message}")
        cli::cli_alert_danger(
          "Failed to process {ind_category} for {current_year}: {e$message}"
        )
      })
    }

    # Clear progress line and close bar
    cat("\r", strrep(" ", 80), "\r", sep = "")
    cli::cli_progress_done(id = ind_pb)

    # ---- Compute derived indicators (eff_cm = CSB x ACT) ----
    if (isTRUE(run_mbg) && length(year_results$raster_paths) > 0) {
      derived_args <- list(
        raster_paths = year_results$raster_paths,
        primary_sf = if (aggregation_level == "adm3") adm3_aligned else adm2_aligned,
        output_dirs = output_dirs,
        country_iso3 = country_iso3,
        survey_year = current_year,
        survey_type = current_survey_type,
        save_rasters = save_rasters,
        cache = cache,
        pop_rast = pop_rast_u5 %||% pop_rast,
        mbg_draws = year_results$mbg_draws,
        population_weighted = population_weighted
      )
      derived <- if (isTRUE(debug)) {
        do.call(.compute_derived_rasters, derived_args)
      } else {
        suppressMessages(withCallingHandlers(
          do.call(.compute_derived_rasters, derived_args),
          message = function(m) {
            if (inherits(m, "cliMessage")) invokeRestart("muffleMessage")
          }
        ))
      }
      for (name in names(derived$mbg_estimates)) {
        year_results$mbg_estimates[[name]] <- derived$mbg_estimates[[name]]
        year_results$mbg_draws[[name]] <- derived$mbg_draws[[name]]
        processed_indicators <- c(processed_indicators, name)
      }
      for (name in names(derived$raster_paths)) {
        year_results$raster_paths[[name]] <- derived$raster_paths[[name]]
      }
    }

    # ---- Summary for this survey ----
    cli::cli_h3("Summary for {current_survey_type} {current_year}")

    processed_indicators <- unique(processed_indicators)

    if (length(processed_indicators) > 0) {
      cli::cli_alert_success(
        "Processed {length(processed_indicators)} indicator(s)"
      )
      if (isTRUE(debug)) {
        cli::cli_alert_info(
          "Indicators: {paste(processed_indicators, collapse = ', ')}"
        )
      }
    }

    # Save cluster data (after summary header so path appears under summary).
    # Gated on `save_cluster_points` so callers can opt out, and routed to
    # `cluster_points_out_path` so coordinate-level files can be kept
    # separate from the combined admin-level outputs.
    if (isTRUE(save_cluster_points) && length(year_results$cluster_data) > 0) {
      .save_cluster_data(
        cluster_data = year_results$cluster_data,
        output_dir = output_dirs$cluster_points,
        country_iso3 = country_iso3,
        survey_year = current_year,
        survey_type = current_survey_type
      )
    }

    n_rasters <- length(year_results$raster_paths)
    if (n_rasters > 0) {
      rel_dir <- .relative_path(output_dirs$rasters)
      cli::cli_alert_success(
        "Saved {n_rasters} raster(s) to {.file {rel_dir}}"
      )
    }

    if (length(skipped_indicators) > 0) {
      cli::cli_alert_warning(
        "Skipped {length(skipped_indicators)} indicator(s):"
      )
      for (ind_name in names(skipped_indicators)) {
        cli::cli_bullets(c(
          "!" = "{.field {ind_name}}: {skipped_indicators[[ind_name]]}"
        ))
      }
    }

    # ---- Build dataset for this year ----

    year_dataset <- .build_final_dataset(
      adm2_sf = adm2_aligned,
      mbg_estimates = year_results$mbg_estimates,
      mbg_draws = year_results$mbg_draws,
      cluster_data = year_results$cluster_data,
      survey_year = current_year,
      survey_type = current_survey_type,
      country_iso3 = country_iso3,
      country_iso2 = country_iso2,
      adm3_sf = adm3_aligned,
      aggregation_level = aggregation_level,
      cluster_interview_months = cluster_interview_months,
      csb_priority_method = csb_priority_method,
      custom_csb_indicator = custom_csb_indicator
    )

    # Apply smart rounding
    year_dataset <- .round_mbg_output(year_dataset)

    # ---- Save outputs for this year ----

    output_basename <- glue::glue(
      "{tolower(country_iso3)}_{tolower(current_survey_type)}_mbg_indicators_{current_year}"
    )

    if (isTRUE(debug)) {
      for (lvl in names(year_dataset)) {
        nr <- nrow(year_dataset[[lvl]])
        nc <- ncol(year_dataset[[lvl]])
        cli::cli_alert_info(
          "Debug: year_dataset${lvl} nrow={.val {nr}}, ncol={.val {nc}}"
        )
      }
    }

    # Coerce to plain character to avoid glue class issues
    output_basename <- as.character(output_basename)

    # Ensure output_basename is a single character string
    if (length(output_basename) != 1) {
      output_basename <- output_basename[1]
    }

    # Write each admin level as a named tab (xlsx) + full list (qs2)
    write_obj <- year_dataset
    # Add data dictionary based on the primary admin level
    primary_key <- if (aggregation_level == "adm3") "adm3" else "adm2"
    primary_df <- year_dataset[[primary_key]]
    if (!is.null(primary_df) && nrow(primary_df) > 0) {
      base_dict <- sntutils::build_dictionary(data = primary_df)
      write_obj[["data_dict"]] <- .enrich_dhs_dictionary(
        base_dict, .mbg_output_column_labels(aggregation_level)
      )
    }

    sntutils::write_snt_data(
      obj = write_obj,
      path = output_dirs$tables,
      data_name = output_basename,
      file_formats = c("xlsx", "qs2"),
      include_date = TRUE,
      n_saved = 3
    )
    output_rel_path <- .relative_path(fs::path(output_dirs$tables, output_basename))
    cli::cli_alert_success("Saved: {.file {output_rel_path}}")

    # Store results for this survey
    all_survey_results[[survey_key]] <- list(
      dataset = year_dataset,
      cluster_data = year_results$cluster_data,
      mbg_estimates = year_results$mbg_estimates,
      raster_paths = year_results$raster_paths,
      skipped_indicators = skipped_indicators,
      processed_indicators = processed_indicators
    )

    # Also add to main results structure
    results$cluster_data[[survey_key]] <- year_results$cluster_data
    results$mbg_estimates[[survey_key]] <- year_results$mbg_estimates
    results$raster_paths[[survey_key]] <- year_results$raster_paths
    results$skipped_indicators[[survey_key]] <- skipped_indicators

    # ---- Data-sufficiency audit for this survey (C6) ----
    survey_audit <- .mbg_survey_audit(
      cluster_data = year_results$cluster_data,
      survey_type = current_survey_type,
      survey_year = current_year
    )
    .mbg_flag_sparse(survey_audit)
    results$survey_audit[[survey_key]] <- survey_audit

  }  # End loop over surveys

  # ---- Collapse the per-survey audit (C6) ----

  results$survey_audit <- tryCatch(
    purrr::list_rbind(results$survey_audit),
    error = function(e) results$survey_audit
  )

  if (is.data.frame(results$survey_audit) &&
        nrow(results$survey_audit) > 0) {
    cli::cli_h2("Survey data audit")
    print(as.data.frame(results$survey_audit))

    if (!is.null(table_out_path)) {
      tryCatch(
        sntutils::write_snt_data(
          obj = list(
            data = results$survey_audit,
            data_dict = sntutils::build_dictionary(
              data = results$survey_audit
            )
          ),
          data_name = glue::glue(
            "{tolower(country_iso3)}_mbg_survey_audit"
          ),
          path = table_out_path,
          file_formats = c("xlsx", "qs2")
        ),
        error = function(e) {
          cli::cli_alert_warning(
            "Could not write survey audit: {conditionMessage(e)}"
          )
        }
      )
    }
  }

  # ---- Build combined final dataset ----

  cli::cli_h2("Building combined dataset")

  # Combine all surveys into one dataset per admin level
  # Each year_dataset is a list(adm0 = ..., adm1 = ..., adm2 = ...)
  all_year_lists <- lapply(names(all_survey_results), function(key) {
    all_survey_results[[key]]$dataset
  })

  # Collect admin level names across all surveys
  all_levels <- unique(unlist(lapply(all_year_lists, names)))
  all_levels <- all_levels[nzchar(all_levels)]

  if (length(all_levels) > 0) {
    # Bind rows per admin level across surveys
    results$final_dataset <- lapply(stats::setNames(all_levels, all_levels), function(lvl) {
      dfs <- lapply(all_year_lists, function(ds) ds[[lvl]])
      dfs <- dfs[!sapply(dfs, is.null)]
      dfs <- dfs[sapply(dfs, function(d) nrow(d) > 0)]
      if (length(dfs) == 0) return(tibble::tibble())
      dplyr::bind_rows(dfs)
    })

    # Apply smart rounding
    results$final_dataset <- .round_mbg_output(results$final_dataset)

    # Save combined dataset when processing multiple surveys
    if (nrow(surveys_to_process) > 1) {
      combined_basename <- as.character(glue::glue(
        "{tolower(country_iso3)}_mbg_indicators_combined"
      ))

      # Write list as multi-tab xlsx + qs2
      write_obj <- results$final_dataset
      primary_key <- if (aggregation_level == "adm3") "adm3" else "adm2"
      primary_df <- results$final_dataset[[primary_key]]
      if (!is.null(primary_df) && nrow(primary_df) > 0) {
        base_dict <- sntutils::build_dictionary(data = primary_df)
        write_obj[["data_dict"]] <- .enrich_dhs_dictionary(
          base_dict, .mbg_output_column_labels(aggregation_level)
        )
      }

      sntutils::write_snt_data(
        obj = write_obj,
        path = output_dirs$tables,
        data_name = combined_basename,
        file_formats = c("xlsx", "qs2"),
        include_date = TRUE,
        n_saved = 3
      )
      combined_rel_path <- .relative_path(
        fs::path(output_dirs$tables, combined_basename)
      )
      cli::cli_alert_success(
        "Saved combined dataset: {.file {combined_rel_path}}"
      )
    }
  } else {
    results$final_dataset <- list(adm0 = tibble::tibble(), adm1 = tibble::tibble(), adm2 = tibble::tibble())
    cli::cli_alert_warning("No data could be processed")
  }

  # ---- Final Summary ----

  cli::cli_h2("Pipeline Summary")

  n_surveys <- nrow(surveys_to_process)
  all_processed <- unique(unlist(lapply(
    all_survey_results, function(x) x$processed_indicators
  )))
  n_indicators <- length(all_processed)
  cli::cli_alert_success(
    "Processed {n_indicators} indicator(s) across {n_surveys} survey(s)"
  )


  # Summarize skipped indicators across all surveys
  all_skipped <- results$skipped_indicators
  if (length(all_skipped) > 0 && any(sapply(all_skipped, length) > 0)) {
    cli::cli_h3("Skipped Indicators Summary")

    for (yr in names(all_skipped)) {
      yr_skipped <- all_skipped[[yr]]
      if (length(yr_skipped) > 0) {
        cli::cli_alert_warning("Survey {.val {yr}}:")
        for (ind_name in names(yr_skipped)) {
          cli::cli_bullets(c(
            "!" = "{.field {ind_name}}: {yr_skipped[[ind_name]]}"
          ))
        }
      }
    }

    # Aggregate common skip reasons
    all_reasons <- unlist(lapply(all_skipped, function(x) {
      if (length(x) > 0) names(x) else character()
    }))

    if (length(all_reasons) > 0) {
      reason_counts <- table(all_reasons)
      cli::cli_alert_info(
        "Most commonly skipped: {paste(names(sort(reason_counts, decreasing = TRUE)[1:min(3, length(reason_counts))]), collapse = ', ')}"
      )
    }
  } else {
    cli::cli_alert_success("All requested indicators were processed successfully")
  }

  cli::cli_alert_success("Pipeline complete!")

  # Safety net: ensure no parallel workers are left running after the MBG
  # pipeline. INLA / mbg internals can spawn worker processes; claiming an
  # explicit cluster here and registering `on.exit(stopCluster)` guarantees
  # those workers are shut down before the function returns.
  cluster <- parallel::makeCluster(parallel::detectCores() - 1)
  on.exit(parallel::stopCluster(cluster), add = TRUE)

  results
}


#' Compute the DHS file types needed for the requested indicator set
#'
#' Resolves the union of DHS module recodes (GE, KR, IR, HR, PR, BR)
#' required to satisfy the indicator categories and individual codes
#' supplied to `run_mbg_pipeline()`. GE is always included because every
#' MBG run needs cluster GPS. When `custom_csb_indicator` is supplied,
#' KR is forced on the load list because the partition operates on
#' `h32*` care-seeking columns from the Children's Recode and the user's
#' meta name (e.g. `"csb_eff"`) is not registered in either the static
#' category-to-recode map or the DHS indicator dictionary.
#'
#' @param indicators Character vector of indicator codes / category
#'   tokens passed to `run_mbg_pipeline()`.
#' @param custom_csb_indicator Validated custom CSB spec (or NULL).
#' @return Unique character vector of DHS file types.
#' @noRd
.compute_file_types_needed <- function(indicators,
                                       custom_csb_indicator = NULL) {
  file_types_needed <- c("GE")  # Always need GPS

  category_file_types <- list(
    pfpr = "PR",
    itn = c("HR", "PR"),
    irs = "HR",
    anc = "IR",
    csb = "KR",
    act = "KR",
    anemia = "PR",
    iptp = "IR",
    epi = "KR",
    u5mr = "BR",
    smc = "KR",
    fever = "KR",
    antimalarial = "KR",
    eff_cm = "KR",
    pop_structure = "PR"
  )

  for (ind in indicators) {
    if (ind %in% names(category_file_types)) {
      file_types_needed <- c(file_types_needed, category_file_types[[ind]])
    } else {
      # Individual indicator code -- resolve via DHS indicator dictionary
      meta <- .mbg_indicator_meta(ind)
      if (!is.na(meta$recode)) {
        # Parse recode field: "HR/PR" -> c("HR", "PR"), "KR+PR" -> c("KR", "PR")
        ft <- unlist(strsplit(meta$recode, "[/+]"))
        file_types_needed <- c(file_types_needed, ft)
      }
    }
  }

  # custom_csb_indicator always partitions h32* care-seeking columns from
  # the KR (Children's Recode) module. The user-defined indicator name
  # (e.g. "csb_eff") is not in category_file_types and the DHS dictionary
  # has no entry for user names, so KR would otherwise be omitted from
  # the load list when no built-in CSB/KR indicator is also requested.
  # Force KR whenever a custom CSB partition is supplied.
  if (!is.null(custom_csb_indicator)) {
    file_types_needed <- c(file_types_needed, "KR")
  }

  unique(file_types_needed)
}


#' Auto-activate Custom CSB Partition in `indicators`
#'
#' Ensures the user-supplied `custom_csb_indicator` partition is
#' actually exercised by the per-survey loop. When the spec is supplied
#' but neither the meta name nor any of the three derived sub-codes
#' appears in `indicators`, the meta name is appended (and an info
#' message is emitted) so cluster data, MBG estimates, rasters and
#' Excel rows are produced for the custom partition.
#'
#' @param indicators Character vector of indicator codes / category
#'   tokens passed to `run_mbg_pipeline()`.
#' @param custom_csb_indicator Validated custom CSB spec (or NULL).
#' @return Possibly-extended character vector of indicators.
#' @noRd
.activate_custom_csb_indicators <- function(indicators,
                                            custom_csb_indicator) {
  if (is.null(custom_csb_indicator)) return(indicators)
  custom_meta  <- custom_csb_indicator$name
  custom_codes <- .custom_csb_indicator_names(custom_csb_indicator)
  custom_tokens <- c(custom_meta, custom_codes)
  if (any(custom_tokens %in% indicators)) return(indicators)
  cli::cli_alert_info(
    "Adding {.val {custom_meta}} to {.arg indicators} (required by {.arg custom_csb_indicator})"
  )
  unique(c(indicators, custom_meta))
}


#' Synthesize a zero-filled cluster_data row set for a custom CSB sub-indicator
#'
#' When MBG was skipped for a custom CSB sub-indicator (e.g. zero numerator
#' across all clusters, or fewer than 5 clusters), the indicator would
#' otherwise be absent from `cluster_data` / `mbg_estimates` / rasters and
#' therefore from the Excel summary. This helper guarantees that every
#' `<name>_dhis|_nondhis|_untreat` sub-indicator the user defined reaches
#' the downstream outputs, even when the value is structurally zero.
#'
#' The synthesized cluster_data carries the same column schema as the
#' real `calc_csb_custom_mbg()` output (`indicator`, `n`, `p`, plus
#' any cluster identifiers present in a sibling sub-indicator) but with
#' `indicator = 0` and `p = 0`. If no sibling sub-indicator is available
#' to copy a cluster scaffold from, an empty 0-row tibble is returned so
#' the downstream MBG run is skipped gracefully (a synthesized
#' `mbg_estimates` row is added separately).
#'
#' @param sibling_dt One of the populated sibling sub-indicator cluster
#'   data tables (used to copy cluster ids / weights). May be NULL.
#' @return Tibble with the same columns as `sibling_dt` and zero numerator.
#' @noRd
.zero_fill_custom_csb_cluster_data <- function(sibling_dt) {
  if (is.null(sibling_dt) || nrow(sibling_dt) == 0) {
    return(tibble::tibble(indicator = integer(0), n = integer(0), p = numeric(0)))
  }
  out <- sibling_dt
  if ("indicator" %in% names(out)) out$indicator <- 0L
  if ("p" %in% names(out)) out$p <- 0
  out
}


#' Synthesize zero-filled adm_estimates for a custom CSB sub-indicator
#'
#' Mirrors the schema produced by `.run_single_mbg()`: a non-sf data frame
#' with admin attribute columns plus `<ind>_mean`, `<ind>_lower`,
#' `<ind>_upper`, `<ind>_pop`. mean/lower/upper are filled with 0.
#'
#' @param indicator_name Character.
#' @param primary_sf sf object whose attributes seed the admin rows.
#' @param pop_rast Optional terra raster used to compute `<ind>_pop`.
#' @return Data frame.
#' @noRd
.zero_fill_custom_csb_adm_estimates <- function(indicator_name,
                                                primary_sf,
                                                pop_rast = NULL) {
  if (is.null(primary_sf) || nrow(primary_sf) == 0) {
    return(NULL)
  }
  base <- sf::st_drop_geometry(primary_sf)
  mean_col  <- paste0(indicator_name, "_mean")
  lower_col <- paste0(indicator_name, "_lower")
  upper_col <- paste0(indicator_name, "_upper")
  pop_col   <- paste0(indicator_name, "_pop")
  pop_values <- if (!is.null(pop_rast)) {
    tryCatch({
      vals <- terra::extract(pop_rast, primary_sf, fun = sum, na.rm = TRUE)[[2]]
      vals[is.na(vals) | vals <= 0] <- NA_real_
      vals
    }, error = function(e) rep(NA_real_, nrow(base)))
  } else {
    rep(NA_real_, nrow(base))
  }
  base[[mean_col]]  <- 0
  base[[lower_col]] <- 0
  base[[upper_col]] <- 0
  base[[pop_col]]   <- pop_values
  base
}


#' Expected Sub-indicator Count per Category
#'
#' Returns the number of sub-indicators produced when a category is processed.
#' Used to pre-compute the progress bar total. Counts match the indicator
#' vectors passed to each `calc_*_mbg()` in `.process_indicator_category()`.
#'
#' @param category Character. Indicator category or individual indicator name.
#' @return Integer. Expected number of sub-indicators.
#' @noRd
.expected_sub_count <- function(category, custom_csb_indicator = NULL) {
  if (!is.null(custom_csb_indicator)) {
    custom_codes <- .custom_csb_indicator_names(custom_csb_indicator)
    if (identical(category, custom_csb_indicator$name)) return(3L)
    if (category %in% custom_codes) return(1L)
  }
  switch(category,
    # Category-level dispatch (processes all sub-indicators)
    pfpr = 4L,
    itn = 10L,
    irs = 1L,
    anc = 5L,
    csb = 11L,
    act = 35L,
    anemia = 3L,
    iptp = 4L,
    epi = 13L,
    u5mr = 1L,
    smc = 1L,
    fever = 1L,
    antimalarial = 2L,
    wealth = 2L,  # Default: prop_poorest and prop_richest
    pop_structure = 6L,  # prop_u5/ov5 plus urban/rural strata
    # Individual pfpr indicators fall through to full pfpr calc
    pfpr_rdt = , pfpr_mic = , pfpr_rdt_u5 = , pfpr_mic_u5 = 4L,
    # Individual ITN indicators process only themselves
    enough_itn = , with_itn = , access_itn = , use_itn = ,
    use_itn_chu5 = , use_itn_preg = , use_itn_if_access = ,
    use_itn_5_10 = , use_itn_10_20 = , use_itn_20plus = 1L,
    # Individual ANC -> full ANC calc
    anc_1plus = , anc_2plus = , anc_3plus = , anc_4plus = , anc_8plus = 5L,
    # Individual CSB -> single sub-indicator
    csb_any = , csb_public = , csb_pub_nochw = , csb_chw = ,
    csb_private = , csb_priv_formal = , csb_pharmacy = ,
    csb_priv_informal = , csb_priv_form_pha = ,
    csb_trained = , csb_none = 1L,
    # Individual wealth-stratified CSB -> single quintile
    csb_q1 = , csb_q2 = , csb_q3 = , csb_q4 = , csb_q5 = 1L,
    # Individual ACT -> full ACT calc
    act_care_seek = , act_am = , act_any_tx_am = ,
    act_trained_am = , act_pub_am = , act_pub_nochw_am = ,
    act_chw_am = , act_priv_am = , act_priv_formal_am = ,
    act_priv_pharm_am = , act_priv_informal_am = ,
    act_priv_form_pha_am = , act_pub = , act_tested = ,
    febrile_rdt_pos = , febrile_rdt_pos_act = ,
    antimal = , antimal_any_tx = , antimal_trained = ,
    antimal_pub = , antimal_pub_nochw = , antimal_chw = ,
    antimal_priv = , antimal_formal = , antimal_pharm = ,
    antimal_priv_informal = , antimal_form_pharm = ,
    mal_dx_am = , mal_dx_pub_am = , mal_dx_pub_nochw_am = ,
    mal_dx_chw_am = , mal_dx_priv_am = , mal_dx_priv_formal_am = ,
    mal_dx_pharm_am = , mal_dx_priv_informal_am = ,
    mal_dx_priv_form_pha_am = 35L,
    # Individual anemia -> full anemia calc
    anemia_any = , anemia_moderate_plus = , anemia_severe = ,
    anemia_mild_only = , anemia_moderate_only = , anemia_severe_only = ,
    severe_anemia = 3L,
    # Individual IPTp -> full IPTp calc
    iptp_1plus = , iptp_2plus = , iptp_3plus = , iptp_4plus = ,
    iptp_1only = , iptp_2only = , iptp_3only = 4L,
    # Individual EPI -> single vaccine calc
    epi_bcg = , epi_dpt1 = , epi_dpt2 = , epi_dpt3 = ,
    epi_polio0 = , epi_polio1 = , epi_polio2 = , epi_polio3 = ,
    epi_measles1 = , epi_measles2 = ,
    epi_vita1 = , epi_vita2 = , epi_malaria = ,
    epi_penta1 = , epi_penta2 = , epi_penta3 = ,
    epi_pneumo1 = , epi_pneumo2 = , epi_pneumo3 = ,
    epi_rota1 = , epi_rota2 = , epi_rota3 = ,
    epi_ipv = , epi_hepb0 = , epi_yellowfever = ,
    epi_any = , epi_never_vaccinated = , epi_fully_vaccinated = 1L,
    # Other individual indicators
    irs_coverage = 1L,
    smc_coverage = 1L,
    antimalarial_public = 2L,
    # Individual wealth indicators
    prop_poorest = , prop_q1 = , prop_poorer = , prop_q2 = ,
    prop_middle = , prop_q3 = , prop_richer = , prop_q4 = ,
    prop_richest = , prop_q5 = 1L,
    # Individual demographic indicators
    prop_u5 = , prop_ov5 = ,
    prop_u5_urban = , prop_u5_rural = ,
    prop_ov5_urban = , prop_ov5_rural = 1L,
    # Default fallback
    1L
  )
}


#' Process Single Indicator Category
#'
#' Internal function to process one indicator category.
#'
#' @noRd
.process_indicator_category <- function(
  category,
  survey_data,
  gps_data,
  adm0_sf,
  adm1_sf,
  adm2_sf,
  adm3_sf = NULL,
  pop_rast,
  pop_rast_u5 = NULL,
  pop_rast_1_2 = NULL,
  pop_rast_5_10 = NULL,
  pop_rast_10_20 = NULL,
  pop_rast_20plus = NULL,
  pop_rast_wra = NULL,
  output_dirs,
  country_iso3,
  survey_year,
  survey_type = "DHS",
  aggregation_level = "adm2",
  run_mbg,
  save_rasters,
  cache,
  csb_priority_method = "all",
  custom_csb_indicator = NULL,
  verbose,
  debug = FALSE,
  population_weighted = TRUE,
  progress_callback = NULL
) {
  # Select population raster based on indicator's target population
  ind_pop_type <- .mbg_indicator_pop_type(
    category, custom_csb_indicator = custom_csb_indicator
  )

  pop_for_indicator <- switch(ind_pop_type,
    u5     = pop_rast_u5     %||% pop_rast,
    `1_2`  = pop_rast_1_2    %||% pop_rast_u5 %||% pop_rast,
    `5_10` = pop_rast_5_10   %||% pop_rast,
    `10_20`= pop_rast_10_20  %||% pop_rast,
    `20plus` = pop_rast_20plus %||% pop_rast,
    wra    = pop_rast_wra    %||% pop_rast,
    pop_rast
  )

  # Log which population raster is being used (debug only)
  if (isTRUE(debug)) {
    pop_label <- if (!is.null(pop_for_indicator) && !identical(pop_for_indicator, pop_rast)) {
      ind_pop_type
    } else {
      "total"
    }
    cli::cli_alert_info(
      "Indicator {.val {category}} pop_type={.val {ind_pop_type}}, using={.val {pop_label}}"
    )
    if (!is.null(pop_for_indicator)) {
      pop_src <- terra::sources(pop_for_indicator)
      cli::cli_alert_info("Population raster: {.file {basename(pop_src)}}")
    }
  }

  results <- list(
    cluster_data = list(),
    mbg_estimates = list(),
    mbg_draws = list(),
    raster_paths = list(),
    skipped = NULL  # Will contain skip reason if indicator was skipped
  )

  # Helper to return skipped result
  skip_indicator <- function(reason) {
    results$skipped <- reason
    return(results)
  }

  # ---- Custom CSB partition dispatch (before built-in switch) ----
  custom_codes <- if (!is.null(custom_csb_indicator)) {
    .custom_csb_indicator_names(custom_csb_indicator)
  } else {
    character(0)
  }
  is_custom_csb_meta <- !is.null(custom_csb_indicator) &&
    identical(category, custom_csb_indicator$name)
  is_custom_csb_sub  <- category %in% custom_codes

  if (is_custom_csb_meta || is_custom_csb_sub) {
    if (!"KR" %in% names(survey_data)) {
      return(skip_indicator("Missing KR data (Children Recode)"))
    }
    cluster_data <- tryCatch({
      full_results <- calc_csb_custom_mbg(
        dhs_kr = survey_data$KR,
        gps_data = gps_data,
        custom_csb_indicator = custom_csb_indicator
      )
      if (is_custom_csb_sub) {
        full_results <- full_results[intersect(category, names(full_results))]
      }
      full_results
    }, error = function(e) {
      results$skipped <<- glue::glue("Calculation error: {e$message}")
      list()
    })

    # Determine which sub-indicator names this dispatch is responsible for
    # so we can guarantee all of them appear in the outputs (zero-filled
    # if necessary). For meta-name dispatch this is all three custom codes;
    # for direct sub-indicator dispatch it is just that single code.
    expected_names <- if (is_custom_csb_meta) custom_codes else category

    primary_sf_local <- if (identical(aggregation_level, "adm3")) {
      adm3_sf
    } else {
      adm2_sf
    }

    if (length(cluster_data) == 0) {
      # Custom partition produced nothing for this survey: still emit
      # zero-filled cluster_data + mbg_estimates so all three sub-indicators
      # appear in the Excel/raster outputs.
      cli::cli_alert_info(
        "Custom CSB: no data from calc_csb_custom_mbg(); zero-filling {.val {expected_names}}"
      )
      for (nm in expected_names) {
        results$cluster_data[[nm]]  <- .zero_fill_custom_csb_cluster_data(NULL)
        results$mbg_estimates[[nm]] <- .zero_fill_custom_csb_adm_estimates(
          nm, primary_sf_local, pop_for_indicator
        )
        if (is.function(progress_callback)) progress_callback(nm)
      }
      return(results)
    }
    for (name in names(cluster_data)) {
      results$cluster_data[[name]] <- cluster_data[[name]]
    }

    # Pick a sibling cluster_data table to scaffold zero-fills (any
    # populated sub-indicator works because they share the same cluster
    # frame; only the indicator/p columns differ).
    sibling_dt <- NULL
    for (nm in names(cluster_data)) {
      if (!is.null(cluster_data[[nm]]) && nrow(cluster_data[[nm]]) > 0) {
        sibling_dt <- cluster_data[[nm]]
        break
      }
    }

    # Run MBG (mirrors built-in path) using shared logic below; jump to end
    # via a goto-style rewrite would complicate the function. Instead, run
    # MBG inline here and return.
    if (run_mbg && requireNamespace("mbg", quietly = TRUE) &&
        requireNamespace("INLA", quietly = TRUE)) {
      for (ind_name in names(cluster_data)) {
        dt <- cluster_data[[ind_name]]
        n_clusters <- if (!is.null(dt)) nrow(dt) else 0L
        if (n_clusters < 5) {
          cli::cli_alert_warning(
            "Skipping MBG for {.val {ind_name}}: only {n_clusters} cluster(s) (need >= 5); zero-filling outputs"
          )
          results$mbg_estimates[[ind_name]] <- .zero_fill_custom_csb_adm_estimates(
            ind_name, primary_sf_local, pop_for_indicator
          )
          if (is.function(progress_callback)) progress_callback(ind_name)
          next
        }
        total_numerator <- if (!is.null(dt)) sum(dt$indicator, na.rm = TRUE) else 0
        if (total_numerator == 0) {
          cli::cli_alert_warning(
            "Skipping MBG for {.val {ind_name}}: numerator is 0 across all clusters; zero-filling outputs"
          )
          results$mbg_estimates[[ind_name]] <- .zero_fill_custom_csb_adm_estimates(
            ind_name, primary_sf_local, pop_for_indicator
          )
          if (is.function(progress_callback)) progress_callback(ind_name)
          next
        }
        mbg_result <- tryCatch({
          .run_single_mbg(
            cluster_dt = dt,
            adm2_sf = adm2_sf,
            adm3_sf = adm3_sf,
            pop_rast = pop_for_indicator,
            indicator_name = ind_name,
            output_dirs = output_dirs,
            country_iso3 = country_iso3,
            survey_year = survey_year,
            survey_type = survey_type,
            aggregation_level = aggregation_level,
            pop_type = ind_pop_type,
            save_rasters = save_rasters,
            cache = cache,
            debug = debug,
            population_weighted = population_weighted
          )
        }, error = function(e) {
          cli::cli_alert_warning("MBG failed for {ind_name}: {e$message}")
          NULL
        })
        if (!is.null(mbg_result)) {
          results$mbg_estimates[[ind_name]] <- mbg_result$adm_estimates
          results$mbg_draws[[ind_name]] <- mbg_result$admin_draws
          if (save_rasters && !is.null(mbg_result$raster_path)) {
            results$raster_paths[[ind_name]] <- mbg_result$raster_path
          }
        } else {
          # MBG failed entirely: still emit a zero-filled estimate so the
          # sub-indicator appears in the Excel summary.
          results$mbg_estimates[[ind_name]] <- .zero_fill_custom_csb_adm_estimates(
            ind_name, primary_sf_local, pop_for_indicator
          )
        }
        if (is.function(progress_callback)) progress_callback(ind_name)
      }
    }

    # Final safety net: synthesize cluster_data + mbg_estimates for any
    # custom sub-indicator that did not appear in the calc output at all
    # (e.g. one of the three buckets had no h32 columns mapped to it for
    # the current survey). This guarantees all three custom sub-indicators
    # always reach Excel/raster downstream.
    for (nm in expected_names) {
      if (is.null(results$cluster_data[[nm]])) {
        results$cluster_data[[nm]] <- .zero_fill_custom_csb_cluster_data(sibling_dt)
      }
      if (is.null(results$mbg_estimates[[nm]])) {
        results$mbg_estimates[[nm]] <- .zero_fill_custom_csb_adm_estimates(
          nm, primary_sf_local, pop_for_indicator
        )
      }
    }

    return(results)
  }

  # Call appropriate MBG prep function based on category
  cluster_data <- switch(category,
    pfpr_rdt = , pfpr_mic = ,
    pfpr_rdt_u5 = , pfpr_mic_u5 = ,
    pfpr = {
      if (!"PR" %in% names(survey_data)) {
        return(skip_indicator("Missing PR data (Person Recode)"))
      }
      tryCatch({
        calc_pfpr_mbg(
          dhs_pr = survey_data$PR,
          gps_data = gps_data,
          indicators = c(
            "pfpr_rdt", "pfpr_mic",
            "pfpr_rdt_u5", "pfpr_mic_u5"
          )
        )
      }, error = function(e) {
        results$skipped <<- glue::glue("Calculation error: {e$message}")
        list()
      })
    },

    itn = {
      missing_ft <- setdiff(c("HR", "PR"), names(survey_data))
      if (length(missing_ft) > 0) {
        return(skip_indicator(
          glue::glue("Missing {paste(missing_ft, collapse = ', ')} data")
        ))
      }
      tryCatch({
        calc_itn_mbg(
          dhs_hr = survey_data$HR,
          dhs_pr = survey_data$PR,
          gps_data = gps_data,
          indicators = c(
            "enough_itn",
            "with_itn",
            "access_itn",
            "use_itn",
            "use_itn_chu5",
            "use_itn_preg",
            "use_itn_5_10",
            "use_itn_10_20",
            "use_itn_20plus",
            "use_itn_if_access"
          )
        )
      }, error = function(e) {
        results$skipped <<- glue::glue("Calculation error: {e$message}")
        list()
      })
    },

    enough_itn = ,
    with_itn = ,
    access_itn = ,
    use_itn = ,
    use_itn_chu5 = ,
    use_itn_preg = ,
    use_itn_if_access = ,
    use_itn_5_10 = ,
    use_itn_10_20 = ,
    use_itn_20plus = {
      missing_ft <- setdiff(c("HR", "PR"), names(survey_data))
      if (length(missing_ft) > 0) {
        return(skip_indicator(
          glue::glue("Missing {paste(missing_ft, collapse = ', ')} data")
        ))
      }
      tryCatch({
        calc_itn_mbg(
          dhs_hr = survey_data$HR,
          dhs_pr = survey_data$PR,
          gps_data = gps_data,
          indicators = category
        )
      }, error = function(e) {
        results$skipped <<- glue::glue("Calculation error: {e$message}")
        list()
      })
    },

    irs_coverage = ,
    irs = {
      if (!"HR" %in% names(survey_data)) {
        return(skip_indicator("Missing HR data (Household Recode)"))
      }
      tryCatch({
        irs_result <- calc_irs_mbg(
          dhs_hr = survey_data$HR,
          gps_data = gps_data
        )
        if (!is.null(irs_result) && nrow(irs_result) > 0) {
          list(irs_coverage = irs_result)
        } else {
          results$skipped <<- "IRS variable not found in survey"
          list()
        }
      }, error = function(e) {
        results$skipped <<- glue::glue("Calculation error: {e$message}")
        list()
      })
    },

    anc_1plus = , anc_2plus = , anc_3plus = , anc_4plus = , anc_8plus = ,
    anc = {
      if (!"IR" %in% names(survey_data)) {
        return(skip_indicator("Missing IR data (Individual Recode)"))
      }
      tryCatch({
        calc_anc_mbg(
          dhs_ir = survey_data$IR,
          gps_data = gps_data,
          indicators = c("anc_1plus", "anc_2plus", "anc_3plus", "anc_4plus", "anc_8plus")
        )
      }, error = function(e) {
        results$skipped <<- glue::glue("Calculation error: {e$message}")
        list()
      })
    },

    csb_any = , csb_public = , csb_pub_nochw = , csb_chw = ,
    csb_private = , csb_priv_formal = , csb_pharmacy = ,
    csb_priv_informal = , csb_priv_form_pha = ,
    csb_trained = , csb_none = ,
    csb = {
      if (!"KR" %in% names(survey_data)) {
        return(skip_indicator("Missing KR data (Children Recode)"))
      }
      # Map prefixed category name -> short form expected by calc_csb_mbg()
      csb_short_map <- c(
        csb_any            = "any",
        csb_public         = "public",
        csb_pub_nochw      = "pub_nochw",
        csb_chw            = "chw",
        csb_private        = "private",
        csb_priv_formal    = "priv_formal",
        csb_pharmacy       = "pharmacy",
        csb_priv_informal  = "priv_informal",
        csb_priv_form_pha  = "priv_form_pha",
        csb_trained        = "trained",
        csb_none           = "none"
      )
      if (identical(category, "csb")) {
        # Meta category: run the full list (legacy behaviour)
        short_indicators <- unname(csb_short_map)
      } else {
        # Individual csb_* category: run only that one sub-indicator
        short_indicators <- csb_short_map[[category]]
      }
      tryCatch({
        calc_csb_mbg(
          dhs_kr = survey_data$KR,
          gps_data = gps_data,
          indicators = short_indicators,
          csb_priority_method = csb_priority_method
        )
      }, error = function(e) {
        results$skipped <<- glue::glue("Calculation error: {e$message}")
        list()
      })
    },

    csb_q1 = , csb_q2 = , csb_q3 = , csb_q4 = , csb_q5 = {
      if (!"KR" %in% names(survey_data)) {
        return(skip_indicator("Missing KR data (Children Recode)"))
      }
      tryCatch({
        # Extract quintile number from indicator name (e.g., "csb_q1" -> 1)
        quintile_num <- as.integer(sub(".*q([1-5])$", "\\1", category))
        calc_csb_by_wealth_mbg(
          dhs_kr = survey_data$KR,
          gps_data = gps_data,
          indicators = "any",
          quintiles = quintile_num,
          csb_priority_method = csb_priority_method
        )
      }, error = function(e) {
        results$skipped <<- glue::glue("Calculation error: {e$message}")
        list()
      })
    },

    act_care_seek = , act_am = , act_any_tx_am = ,
    act_trained_am = , act_pub_am = , act_pub_nochw_am = ,
    act_chw_am = , act_priv_am = , act_priv_formal_am = ,
    act_priv_pharm_am = , act_priv_informal_am = ,
    act_priv_form_pha_am = ,
    act_tested = , act_pub = ,
    febrile_rdt_pos = , febrile_rdt_pos_act = ,
    antimal = , antimal_any_tx = , antimal_trained = ,
    antimal_pub = , antimal_pub_nochw = , antimal_chw = ,
    antimal_priv = , antimal_formal = , antimal_pharm = ,
    antimal_priv_informal = , antimal_form_pharm = ,
    mal_dx_am = , mal_dx_pub_am = , mal_dx_pub_nochw_am = ,
    mal_dx_chw_am = , mal_dx_priv_am = , mal_dx_priv_formal_am = ,
    mal_dx_pharm_am = , mal_dx_priv_informal_am = ,
    mal_dx_priv_form_pha_am = ,
    act = {
      if (!"KR" %in% names(survey_data)) {
        return(skip_indicator("Missing KR data (Children Recode)"))
      }
      tryCatch({
        calc_act_mbg(
          dhs_kr = survey_data$KR,
          gps_data = gps_data,
          indicators = c(
            "act", "act_care_seek", "act_am",
            "act_any_tx_am", "act_trained_am", "act_pub_am",
            "act_pub_nochw_am", "act_chw_am", "act_priv_am",
            "act_priv_formal_am", "act_priv_pharm_am",
            "act_priv_informal_am", "act_priv_form_pha_am",
            "act_pub", "act_tested",
            "antimal", "antimal_any_tx",
            "antimal_trained", "antimal_pub",
            "antimal_pub_nochw", "antimal_chw",
            "antimal_priv", "antimal_formal",
            "antimal_pharm", "antimal_priv_informal",
            "antimal_form_pharm",
            "mal_dx_am", "mal_dx_pub_am", "mal_dx_pub_nochw_am",
            "mal_dx_chw_am", "mal_dx_priv_am", "mal_dx_priv_formal_am",
            "mal_dx_pharm_am", "mal_dx_priv_informal_am",
            "mal_dx_priv_form_pha_am"
          )
        )
      }, error = function(e) {
        results$skipped <<- glue::glue("Calculation error: {e$message}")
        list()
      })
    },

    anemia_any = , anemia_moderate_plus = , anemia_severe = ,
    anemia_mild_only = , anemia_moderate_only = , anemia_severe_only = ,
    severe_anemia = ,
    anemia = {
      if (!"PR" %in% names(survey_data)) {
        return(skip_indicator("Missing PR data (Person Recode)"))
      }
      tryCatch({
        calc_anemia_mbg(
          dhs_pr = survey_data$PR,
          gps_data = gps_data,
          indicators = c("any", "moderate_plus", "severe")
        )
      }, error = function(e) {
        results$skipped <<- glue::glue("Calculation error: {e$message}")
        list()
      })
    },

    iptp_1plus = , iptp_2plus = , iptp_3plus = , iptp_4plus = ,
    iptp_1only = , iptp_2only = , iptp_3only = ,
    iptp = {
      if (!"IR" %in% names(survey_data)) {
        return(skip_indicator("Missing IR data (Individual Recode)"))
      }
      tryCatch({
        calc_iptp_mbg(
          dhs_ir = survey_data$IR,
          gps_data = gps_data,
          indicators = c("iptp_1plus", "iptp_2plus", "iptp_3plus", "iptp_4plus")
        )
      }, error = function(e) {
        results$skipped <<- glue::glue("Calculation error: {e$message}")
        list()
      })
    },

    epi_bcg = , epi_dpt1 = , epi_dpt2 = , epi_dpt3 = ,
    epi_polio0 = , epi_polio1 = , epi_polio2 = , epi_polio3 = ,
    epi_measles1 = , epi_measles2 = ,
    epi_vita1 = , epi_vita2 = , epi_malaria = ,
    epi_penta1 = , epi_penta2 = , epi_penta3 = ,
    epi_pneumo1 = , epi_pneumo2 = , epi_pneumo3 = ,
    epi_rota1 = , epi_rota2 = , epi_rota3 = ,
    epi_ipv = , epi_hepb0 = , epi_yellowfever = ,
    epi_any = , epi_never_vaccinated = , epi_fully_vaccinated = {
      # Individual EPI indicator: compute only the requested vaccine
      if (!"KR" %in% names(survey_data)) {
        return(skip_indicator("Missing KR data (Children Recode)"))
      }
      epi_vaccine <- sub("^epi_", "", category)
      tryCatch({
        calc_epi_mbg(
          dhs_kr = survey_data$KR,
          gps_data = gps_data,
          indicators = epi_vaccine
        )
      }, error = function(e) {
        results$skipped <<- glue::glue("Calculation error: {e$message}")
        list()
      })
    },

    epi = {
      if (!"KR" %in% names(survey_data)) {
        return(skip_indicator("Missing KR data (Children Recode)"))
      }
      tryCatch({
        calc_epi_mbg(
          dhs_kr = survey_data$KR,
          gps_data = gps_data,
          indicators = c(
            "bcg", "dpt1", "dpt2", "dpt3",
            "polio0", "polio1", "polio2", "polio3",
            "measles1", "measles2",
            "fully_vaccinated", "any", "never_vaccinated"
          )
        )
      }, error = function(e) {
        results$skipped <<- glue::glue("Calculation error: {e$message}")
        list()
      })
    },

    u5mr = {
      if (!"BR" %in% names(survey_data)) {
        return(skip_indicator("Missing BR data (Births Recode)"))
      }
      tryCatch({
        calc_u5mr_mbg(
          dhs_br = survey_data$BR,
          gps_data = gps_data
        )
      }, error = function(e) {
        results$skipped <<- glue::glue("Calculation error: {e$message}")
        list()
      })
    },

    smc_coverage = ,
    smc = {
      if (!"KR" %in% names(survey_data)) {
        return(skip_indicator("Missing KR data (Children Recode)"))
      }
      tryCatch({
        smc_result <- calc_smc_mbg(
          dhs_kr = survey_data$KR,
          gps_data = gps_data
        )
        if (!is.null(smc_result) && nrow(smc_result) > 0) {
          list(smc_coverage = smc_result)
        } else {
          results$skipped <<- "SMC variable not found in survey"
          list()
        }
      }, error = function(e) {
        results$skipped <<- glue::glue("Calculation error: {e$message}")
        list()
      })
    },

    fever = {
      if (!"KR" %in% names(survey_data)) {
        return(skip_indicator("Missing KR data (Children Recode)"))
      }
      tryCatch({
        calc_fever_mbg(
          dhs_kr = survey_data$KR,
          gps_data = gps_data
        )
      }, error = function(e) {
        results$skipped <<- glue::glue("Calculation error: {e$message}")
        list()
      })
    },

    antimalarial_public = ,
    antimalarial = {
      if (!"KR" %in% names(survey_data)) {
        return(skip_indicator("Missing KR data (Children Recode)"))
      }
      tryCatch({
        calc_antimalarial_mbg(
          dhs_kr = survey_data$KR,
          gps_data = gps_data,
          indicators = c("antimalarial", "antimalarial_public")
        )
      }, error = function(e) {
        results$skipped <<- glue::glue("Calculation error: {e$message}")
        list()
      })
    },

    prop_poorest = , prop_q1 = , prop_poorer = , prop_q2 = ,
    prop_middle = , prop_q3 = , prop_richer = , prop_q4 = ,
    prop_richest = , prop_q5 = ,
    wealth = {
      if (!"HR" %in% names(survey_data)) {
        return(skip_indicator("Missing HR data (Household Recode)"))
      }
      tryCatch({
        calc_wealth_mbg(
          dhs_hr = survey_data$HR,
          gps_data = gps_data,
          indicators = c("prop_poorest", "prop_richest")
        )
      }, error = function(e) {
        results$skipped <<- glue::glue("Calculation error: {e$message}")
        list()
      })
    },

    prop_u5 = , prop_ov5 = ,
    prop_u5_urban = , prop_u5_rural = ,
    prop_ov5_urban = , prop_ov5_rural = ,
    pop_structure = {
      if (!"PR" %in% names(survey_data)) {
        return(skip_indicator("Missing PR data (Person Recode)"))
      }
      tryCatch({
        calc_pop_structure_mbg(
          dhs_pr = survey_data$PR,
          gps_data = gps_data,
          indicators = if (identical(category, "pop_structure")) {
            c(
              "prop_u5", "prop_ov5",
              "prop_u5_urban", "prop_u5_rural",
              "prop_ov5_urban", "prop_ov5_rural"
            )
          } else {
            category
          }
        )
      }, error = function(e) {
        results$skipped <<- glue::glue("Calculation error: {e$message}")
        list()
      })
    },

    {
      # Unknown indicator
      return(skip_indicator(glue::glue("Unknown indicator category")))
    }
  )

  # Check if indicator was skipped due to empty results
  if (length(cluster_data) == 0) {
    if (is.null(results$skipped)) {
      results$skipped <- "No data returned from calculation"
    }
    return(results)
  }

  # Store cluster data
  for (name in names(cluster_data)) {
    results$cluster_data[[name]] <- cluster_data[[name]]
  }

  # Run MBG if enabled
  if (run_mbg && requireNamespace("mbg", quietly = TRUE)) {
    # Pre-flight check: verify INLA is available before entering the loop
    if (!requireNamespace("INLA", quietly = TRUE)) {
      cli::cli_alert_warning(
        "INLA not installed -- skipping MBG model fitting for all indicators"
      )
      return(results)
    }

    mbg_indicators <- names(cluster_data)
    mbg_indicators <- mbg_indicators[!grepl("^pfpr_combined_", mbg_indicators)]

    for (ind_name in mbg_indicators) {

      # Resolve per-indicator pop type (may differ from category-level default)
      mbg_pop_type <- .mbg_indicator_pop_type(ind_name)
      mbg_pop_rast <- switch(mbg_pop_type,
        u5      = pop_rast_u5      %||% pop_rast,
        `1_2`   = pop_rast_1_2     %||% pop_rast_u5 %||% pop_rast,
        `5_10`  = pop_rast_5_10    %||% pop_rast,
        `10_20` = pop_rast_10_20   %||% pop_rast,
        `20plus`= pop_rast_20plus  %||% pop_rast,
        wra     = pop_rast_wra     %||% pop_rast,
        pop_rast
      )

      # Skip indicators with too few clusters for MBG
      dt <- cluster_data[[ind_name]]
      n_clusters <- if (!is.null(dt)) nrow(dt) else 0L
      if (n_clusters < 5) {
        cli::cli_alert_warning(
          "Skipping MBG for {.val {ind_name}}: only {n_clusters} cluster(s) (need >= 5)"
        )
        if (is.function(progress_callback)) progress_callback(ind_name)
        next
      }

      # Skip indicators where total numerator is zero (structurally absent)
      total_numerator <- if (!is.null(dt)) sum(dt$indicator, na.rm = TRUE) else 0
      if (total_numerator == 0) {
        cli::cli_alert_warning(
          "Skipping MBG for {.val {ind_name}}: numerator is 0 across all clusters"
        )
        if (is.function(progress_callback)) progress_callback(ind_name)
        next
      }

      if (isTRUE(debug)) {
        cli::cli_alert_info("Running MBG for {ind_name} ({n_clusters} clusters, pop={mbg_pop_type})...")
      }

      mbg_result <- tryCatch({
        .run_single_mbg(
          cluster_dt = cluster_data[[ind_name]],
          adm2_sf = adm2_sf,
          adm3_sf = adm3_sf,
          pop_rast = mbg_pop_rast,
          indicator_name = ind_name,
          output_dirs = output_dirs,
          country_iso3 = country_iso3,
          survey_year = survey_year,
          survey_type = survey_type,
          aggregation_level = aggregation_level,
          pop_type = mbg_pop_type,
          save_rasters = save_rasters,
          cache = cache,
          debug = debug,
          population_weighted = population_weighted
        )
      }, error = function(e) {
        cli::cli_alert_warning("MBG failed for {ind_name}: {e$message}")
        NULL
      })

      if (!is.null(mbg_result)) {
        results$mbg_estimates[[ind_name]] <- mbg_result$adm_estimates
        results$mbg_draws[[ind_name]] <- mbg_result$admin_draws
        if (save_rasters && !is.null(mbg_result$raster_path)) {
          results$raster_paths[[ind_name]] <- mbg_result$raster_path
        }
      }

      if (is.function(progress_callback)) progress_callback(ind_name)
    }
  }

  results
}


#' Check qs2 Package Availability
#'
#' @noRd
.check_qs2_pkg <- function() {
  if (!requireNamespace("qs2", quietly = TRUE)) {
    cli::cli_warn(c(
      "Package {.pkg qs2} is not installed - cluster data will not be saved",
      "i" = "Install with: install.packages('qs2')"
    ))
    return(FALSE)
  }
  TRUE
}


#' Column labels for MBG pipeline output
#'
#' Returns a tibble of variable-level labels used by
#' `.enrich_dhs_dictionary()` to override generic auto-labels
#' in the data dictionary tab.
#'
#' @return A tibble with columns `variable` and `label_en`.
#' @noRd
.mbg_output_column_labels <- function(aggregation_level = "adm2") {
  labels <- tibble::tribble(
    ~variable,                ~label_en,
    "survey_id",              "Survey identifier (e.g. TG2013DHS)",
    "iso3",                   "ISO 3166-1 alpha-3 country code",
    "iso2",                   "ISO 3166-1 alpha-2 country code",
    "survey_type",            "Survey type (DHS, MIS, AIS, etc.)",
    "survey_year",            "Survey year",
    "median_survey_month",    "Median interview month across clusters in this admin unit",
    "adm0",                   "Administrative level 0 (country)",
    "adm1",                   "Administrative level 1 (province/region)",
    "adm2",                   "Administrative level 2 (district/health zone)",
    "type",                   "Estimation type (mbg = model-based geostatistics)",
    "geo_source",             "Geographic data source (gps = GPS cluster coordinates)",
    "point",                  "Point estimate (posterior mean, percentage or per-1000)",
    "ci_l",                   "Lower bound of 95% credible interval",
    "ci_u",                   "Upper bound of 95% credible interval",
    "numerator",              "Estimated numerator (population-based from raster)",
    "denominator",            "Estimated denominator (total population from raster)",
    "survey_numerator",       "Unweighted survey numerator (sum of indicator values across DHS clusters)",
    "survey_denominator",     "Unweighted survey denominator (sum of sample sizes across DHS clusters)",
    "n_survey_clusters",      "Number of DHS survey clusters in admin unit",
    "indicator",              "Indicator name (human-readable)",
    "indicator_code",         "Indicator code (machine-readable, matches dhs_dictionary())",
    "numerator_description",  "Description of numerator",
    "denominator_description","Description of denominator",
    "notes",      "Biological/methodological reason for age restriction"
  )

  if (aggregation_level == "adm3") {
    adm3_row <- tibble::tibble(
      variable = "adm3",
      label_en = "Administrative level 3 (commune/sub-district)"
    )
    labels <- dplyr::bind_rows(labels, adm3_row)
  }

  labels
}


#' Get Indicator Labels
#'
#' Maps indicator prefixes to meaningful column labels for numerator/denominator.
#'
#' @param ind_name Character. The indicator name (e.g., "pfpr_rdt_u5").
#'
#' @return List with `numerator` and `denominator` label strings.
#'
#' @noRd
.get_indicator_labels <- function(ind_name) {
  # Map indicator prefixes to meaningful labels
  labels <- list(
    numerator = "numerator",
    denominator = "denominator"
  )

  if (grepl("^pfpr_", ind_name)) {
    labels <- list(numerator = "n_positive", denominator = "n_tested")
  } else if (grepl("^(enough_itn|with_itn)", ind_name)) {
    labels <- list(numerator = "n_hh_with_itn", denominator = "n_households")
  } else if (grepl("^access_itn", ind_name)) {
    labels <- list(numerator = "n_with_access", denominator = "n_individuals")
  } else if (grepl("^use_itn", ind_name)) {
    labels <- list(numerator = "n_used_itn", denominator = "n_eligible")
  } else if (grepl("^u5mr", ind_name)) {
    labels <- list(numerator = "n_deaths", denominator = "n_exposed")
  } else if (grepl("^anc", ind_name)) {
    labels <- list(numerator = "n_with_visits", denominator = "n_women")
  } else if (grepl("^febrile_rdt_pos", ind_name)) {
    labels <- list(numerator = "n_positive", denominator = "n_tested")
  } else if (grepl("^mal_dx", ind_name)) {
    labels <- list(numerator = "n_tested", denominator = "n_febrile")
  } else if (grepl("^act", ind_name)) {
    labels <- list(numerator = "n_received_act", denominator = "n_febrile")
  } else if (grepl("^antimal", ind_name)) {
    labels <- list(numerator = "n_antimalarial", denominator = "n_febrile")
  } else if (grepl("^csb_", ind_name)) {
    labels <- list(numerator = "n_sought_care", denominator = "n_febrile")
  } else if (grepl("^anemia", ind_name)) {
    labels <- list(numerator = "n_anemic", denominator = "n_tested_hb")
  } else if (grepl("^iptp", ind_name)) {
    labels <- list(numerator = "n_received_sp", denominator = "n_women")
  } else if (grepl("^irs", ind_name)) {
    labels <- list(numerator = "n_sprayed", denominator = "n_households")
  } else if (grepl("^epi_|^bcg|^dpt|^measles|^polio", ind_name)) {
    labels <- list(numerator = "n_vaccinated", denominator = "n_children")
  } else if (grepl("^smc", ind_name)) {
    labels <- list(numerator = "n_received_smc", denominator = "n_children")
  } else if (grepl("^fever", ind_name)) {
    labels <- list(numerator = "n_fever", denominator = "n_children")
  }

  labels
}


#' Save Cluster Data to qs2 Files
#'
#' Saves cluster-level data for each indicator as versioned qs2 files.
#'
#' Uses \code{sntutils::write_snt_data()} for date-stamped versioning
#' and automatic pruning of older versions (keeps 3 newest by default).
#'
#' @param cluster_data Named list of data.tables from calc_*_mbg functions.
#' @param output_dir Directory to save files.
#' @param country_iso3 Three-letter ISO country code.
#' @param survey_year Survey year.
#' @param survey_type Survey type (e.g., "DHS", "MIS").
#'
#' @return Invisible character vector of saved file paths.
#'
#' @noRd
.save_cluster_data <- function(
  cluster_data,
  output_dir,
  country_iso3,
  survey_year,
  survey_type = "DHS"
) {
  # Validate required parameters
  if (is.null(country_iso3) || is.na(country_iso3) || !nzchar(country_iso3)) {
    cli::cli_abort("country_iso3 must be a non-empty string")
  }
  if (is.null(survey_year) || is.na(survey_year)) {
    cli::cli_abort("survey_year must be non-NA")
  }
  if (is.null(survey_type) || is.na(survey_type) || !nzchar(survey_type)) {
    survey_type <- "DHS"  # Fallback to default
    cli::cli_warn("survey_type is NA or empty, using default: {.val DHS}")
  }

  fs::dir_create(output_dir)
  saved_files <- character()

  for (ind_name in names(cluster_data)) {
    dt <- cluster_data[[ind_name]]
    if (is.null(dt) || nrow(dt) == 0) next

    # Convert to tibble to avoid data.table namespace issues
    df <- tibble::as_tibble(dt)

    # Combined tables already have final column names -- save directly
    if (!grepl("^pfpr_combined_", ind_name)) {
      labels <- .get_indicator_labels(ind_name)

      df <- df |>
        dplyr::mutate(
          !!labels$numerator := .data$indicator,
          !!labels$denominator := .data$samplesize,
          prop_raw = .data$indicator / .data$samplesize
        ) |>
        dplyr::select(-"indicator", -"samplesize")
    }

    # Versioned save: {country}_{indicator}_cluster_points_{type}_{year}_v{date}.qs2
    data_name <- glue::glue(
      "{tolower(country_iso3)}_{ind_name}_cluster_points_{tolower(survey_type)}_{survey_year}"
    )
    data_name <- as.character(data_name)

    write_result <- sntutils::write_snt_data(
      obj = df,
      path = output_dir,
      data_name = data_name,
      file_formats = "qs2",
      include_date = TRUE,
      n_saved = 3
    )
    saved_files <- c(saved_files, write_result$path)
  }

  if (length(saved_files) > 0) {
    rel_dir <- .relative_path(output_dir)
    cli::cli_alert_success(
      "Saved {length(saved_files)} cluster dataset(s) to {.file {rel_dir}}"
    )
  }

  invisible(saved_files)
}


#' Run Single MBG Model
#'
#' @noRd
.run_single_mbg <- function(
  cluster_dt,
  adm2_sf,
  adm3_sf = NULL,

  pop_rast,
  indicator_name,
  output_dirs,
  country_iso3,
  survey_year,
  survey_type = "DHS",
  aggregation_level = "adm2",
  pop_type = "all",
  save_rasters,
  cache,
  debug = FALSE,
  population_weighted = TRUE
) {
  # Validate population raster

  if (is.null(pop_rast)) {
    cli::cli_abort("Population raster is NULL - cannot run MBG")
  }

  # Ensure pop_rast has a valid source file (terra rasters can lose source)
  pop_source <- terra::sources(pop_rast)
  if (is.null(pop_source) || pop_source == "" || !file.exists(pop_source)) {
    cli::cli_abort(c(
      "Population raster has no valid source file",
      "i" = "Source: {.val {pop_source}}",
      "i" = "This can happen if the raster was modified in-memory"
    ))
  }

  # Ensure intermediate output directory exists
  if (is.null(output_dirs$intermediate) || output_dirs$intermediate == "") {
    cli::cli_abort(c(
      "Intermediate output directory is not set",
      "i" = "Received: {.val {output_dirs$intermediate}}",
      "i" = "Pass {.arg intermediate_out_path} to the pipeline function"
    ))
  }
  fs::dir_create(output_dirs$intermediate)

  # Pre-compute expected raster paths (used for cache check and saving)
  raster_base <- glue::glue(
    "{tolower(country_iso3)}_{indicator_name}_mbg_{tolower(survey_type)}_{survey_year}"
  )
  expected_raster_paths <- list(
    mean  = fs::path(output_dirs$rasters, paste0(raster_base, "_mean.tif")),
    lower = fs::path(output_dirs$rasters, paste0(raster_base, "_lower.tif")),
    upper = fs::path(output_dirs$rasters, paste0(raster_base, "_upper.tif"))
  )
  # Posterior draws averaged over each admin unit, needed for the intervals
  draws_file <- fs::path(
    output_dirs$intermediate,
    paste0(raster_base, "_", aggregation_level, "_draws.rds")
  )

  # Determine primary polygon based on aggregation level
  if (isTRUE(debug)) cli::cli_alert_info("MBG aggregation level: {.val {aggregation_level}}")
  if (aggregation_level == "adm3") {
    primary_sf <- adm3_sf
    polygon_id_field <- "adm3"
    agg_levels <- list(adm3 = c("adm3", "adm2", "adm1", "adm0"))
    cache_suffix <- paste0("adm3_", pop_type, "_", survey_year)
  } else {
    primary_sf <- adm2_sf
    polygon_id_field <- "adm2"
    agg_levels <- list(adm2 = c("adm2", "adm1", "adm0"))
    cache_suffix <- paste0("adm2_", pop_type, "_", survey_year)
  }

  # Debug: Show input summary
  if (isTRUE(debug)) {
    pop_rel_path <- .relative_path(pop_source)
    interm_rel_path <- .relative_path(output_dirs$intermediate)
    cli::cli_h3("Debug: MBG Inputs for {indicator_name}")
    cli::cli_alert_info("Cluster data: {.val {nrow(cluster_dt)}} rows")
    cli::cli_alert_info("Aggregation level: {.val {aggregation_level}}")
    cli::cli_alert_info("Primary polygons: {.val {nrow(primary_sf)}} features")
    cli::cli_alert_info("Population raster: {.file {pop_rel_path}}")
    cli::cli_alert_info("Intermediate dir: {.file {interm_rel_path}}")
  }

  # ---- Cache prediction rasters (early return) ----
  # If all three prediction rasters exist from a prior run, load them directly
  # and skip the entire MBG model fitting process
  if (isTRUE(cache) && isTRUE(save_rasters)) {
    all_rasters_exist <- all(vapply(
      expected_raster_paths, fs::file_exists, logical(1)
    ))

    if (all_rasters_exist) {
      if (isTRUE(debug)) cli::cli_alert_info("Using cached prediction rasters for {.val {indicator_name}}")

      cached_rasters <- lapply(expected_raster_paths, terra::rast)

      mean_col <- paste0(indicator_name, "_mean")
      lower_col <- paste0(indicator_name, "_lower")
      upper_col <- paste0(indicator_name, "_upper")
      pop_col <- paste0(indicator_name, "_pop")
      multiplier <- .mbg_indicator_multiplier(indicator_name)

      weights <- .population_weights(
        if (isTRUE(population_weighted)) pop_rast, cached_rasters$mean
      )
      mean_values <- .areal_mean(
        cached_rasters$mean, primary_sf, weights
      ) * multiplier
      mean_values[is.nan(mean_values)] <- NA_real_
      admin_draws <- if (fs::file_exists(draws_file)) readRDS(draws_file)

      # Rasters saved without matching draws cannot give intervals for admin
      # units, so the model is refitted below
      if (.draws_match(admin_draws, mean_values, 1e-4 * multiplier)) {
        interval <- .draws_interval(admin_draws)

        # Extract population totals per admin unit
        pop_values <- terra::extract(
          pop_rast, primary_sf, fun = sum, na.rm = TRUE
        )[[2]]
        pop_values[is.na(pop_values) | pop_values <= 0] <- NA_real_

        adm_estimates <- primary_sf |>
          sf::st_drop_geometry() |>
          dplyr::mutate(
            !!mean_col := mean_values,
            !!lower_col := interval[, "lower"],
            !!upper_col := interval[, "upper"],
            !!pop_col := pop_values
          )

        return(list(
          adm_estimates = adm_estimates,
          admin_draws = admin_draws,
          raster_path = expected_raster_paths,
          cell_predictions = NULL
        ))
      }
      cli::cli_alert_info(
        "No matching draws for the cached {.val {indicator_name}} rasters; refitting the model."
      )
    }
  }

  primary_vect <- terra::vect(primary_sf)
  # Use a unique integer row index as the polygon ID to avoid failures when
  # admin names are duplicated across provinces (e.g. two "Central" districts).
  # adm estimates are extracted via terra::extract() directly on primary_sf so
  # this does not affect output column names or values.
  primary_vect$poly_id <- seq_len(nrow(primary_vect))
  polygon_id_field <- "poly_id"

  # ---- Cache ID raster ----
  id_raster_file <- fs::path(
    output_dirs$intermediate,
    glue::glue("{tolower(country_iso3)}_id_raster_{cache_suffix}.tif")
  )

  if (isTRUE(cache) && fs::file_exists(id_raster_file)) {
    if (isTRUE(debug)) cli::cli_alert_info("Using cached ID raster ({cache_suffix})")
    id_raster <- terra::rast(id_raster_file)
  } else {
    if (isTRUE(debug)) cli::cli_alert_info("Building ID raster ({cache_suffix})...")
    build_id_raster <- utils::getFromNamespace("build_id_raster", "mbg")
    id_raster <- build_id_raster(
      polygons = primary_vect,
      template_raster = pop_rast
    )
    terra::writeRaster(id_raster, id_raster_file, overwrite = TRUE)
    if (isTRUE(debug)) {
      rel_path <- .relative_path(id_raster_file)
      cli::cli_alert_success("Saved ID raster: {.file {rel_path}}")
    }
  }

  if (isTRUE(debug)) {
    cli::cli_alert_info("ID raster dims: {.val {terra::nrow(id_raster)}} x {.val {terra::ncol(id_raster)}}")
  }

  # ---- Cache aggregation table ----
  agg_file <- fs::path(
    output_dirs$intermediate,
    glue::glue("{tolower(country_iso3)}_aggregation_table_{cache_suffix}.parquet")
  )

  if (isTRUE(cache) && fs::file_exists(agg_file)) {
    if (isTRUE(debug)) cli::cli_alert_info("Using cached aggregation table ({cache_suffix})")
    aggregation_table <- arrow::read_parquet(agg_file)
  } else {
    if (isTRUE(debug)) cli::cli_alert_info("Building aggregation table ({cache_suffix})...")
    build_aggregation_table <- utils::getFromNamespace("build_aggregation_table", "mbg")
    aggregation_table <- build_aggregation_table(
      polygons = primary_vect,
      id_raster = id_raster,
      polygon_id_field = polygon_id_field,
      verbose = FALSE
    )
    arrow::write_parquet(aggregation_table, agg_file)
    if (isTRUE(debug)) {
      rel_path <- .relative_path(agg_file)
      cli::cli_alert_success("Saved aggregation table: {.file {rel_path}}")
    }
  }

  if (isTRUE(debug)) {
    cli::cli_alert_info("Aggregation table: {.val {nrow(aggregation_table)}} rows")
  }

  # Run MBG
  if (isTRUE(debug)) cli::cli_alert_info("Running MBG model...")
  MbgModelRunner <- utils::getFromNamespace("MbgModelRunner", "mbg")
  model_runner <- MbgModelRunner$new(
    input_data = cluster_dt,
    id_raster = id_raster,
    # Intercept-only model. Do not pass a constant raster as a covariate: mbg
    # shrinks covariates towards zero, which pulls estimates towards 50%.
    covariate_rasters = NULL,
    use_covariates = FALSE,
    aggregation_table = aggregation_table,
    aggregation_levels = agg_levels,
    population_raster = pop_rast,
    verbose = FALSE
  )

  if (isTRUE(debug)) {
    model_runner$run_mbg_pipeline()
  } else {
    suppressMessages(invisible(utils::capture.output(
      model_runner$run_mbg_pipeline(),
      type = "output"
    )))
  }
  if (isTRUE(debug)) cli::cli_alert_success("MBG model complete")

  # Extract predictions and ensure they are SpatRaster objects
  cell_preds <- model_runner$grid_cell_predictions
  for (.pred_name in c("cell_pred_mean", "cell_pred_lower", "cell_pred_upper")) {
    .pred <- cell_preds[[.pred_name]]
    if (!is.null(.pred) && !inherits(.pred, "SpatRaster")) {
      cell_preds[[.pred_name]] <- terra::setValues(id_raster, as.vector(.pred))
    }
  }

  # Save rasters (mean, lower, upper)
  raster_path <- NULL
  if (save_rasters) {
    fs::dir_create(output_dirs$rasters)
    raster_path <- expected_raster_paths

    rasters_to_save <- list(
      mean  = cell_preds$cell_pred_mean,
      lower = cell_preds$cell_pred_lower,
      upper = cell_preds$cell_pred_upper
    )

    for (rast_name in names(rasters_to_save)) {
      terra::writeRaster(
        rasters_to_save[[rast_name]],
        expected_raster_paths[[rast_name]],
        overwrite = TRUE
      )
      if (isTRUE(debug)) {
        rel_path <- .relative_path(expected_raster_paths[[rast_name]])
        cli::cli_alert_success("Saved raster ({rast_name}): {.file {rel_path}}")
      }
    }
  }

  # Extract ADM estimates at the primary aggregation level
  mean_col <- paste0(indicator_name, "_mean")
  lower_col <- paste0(indicator_name, "_lower")
  upper_col <- paste0(indicator_name, "_upper")
  pop_col <- paste0(indicator_name, "_pop")

  multiplier <- .mbg_indicator_multiplier(indicator_name)

  # Extract population totals per admin unit
  pop_values <- terra::extract(
    pop_rast, primary_sf, fun = sum, na.rm = TRUE
  )[[2]]
  pop_values[is.na(pop_values) | pop_values <= 0] <- NA_real_

  # Interval of each admin unit's own draws, not the average of pixel bounds
  weights <- .population_weights(
    if (isTRUE(population_weighted)) pop_rast, cell_preds$cell_pred_mean
  )
  admin_draws <- .areal_draws(
    cell_preds$cell_draws, id_raster, primary_sf, weights
  ) * multiplier
  interval <- .draws_interval(admin_draws)
  if (save_rasters) saveRDS(admin_draws, draws_file)

  adm_estimates <- primary_sf |>
    sf::st_drop_geometry() |>
    dplyr::mutate(
      !!mean_col := .areal_mean(
        cell_preds$cell_pred_mean, primary_sf, weights
      ) * multiplier,
      !!lower_col := interval[, "lower"],
      !!upper_col := interval[, "upper"],
      !!pop_col := pop_values
    )

  list(
    adm_estimates = adm_estimates,
    admin_draws = admin_draws,
    raster_path = raster_path,
    cell_predictions = cell_preds
  )
}


#' Compute Derived Rasters (Effective Coverage)
#'
#' Multiplies component raster surfaces to produce derived
#' indicators. By default produces effective case management
#' coverage:
#' \itemize{
#'   \item \code{eff_cm_any}: CSB(any) x ACT(among AM)
#'   \item \code{eff_cm_public}: CSB(public) x ACT(public+AM)
#' }
#'
#' @param raster_paths Named list of raster paths from the
#'   indicator loop. Each element is a list with \code{mean},
#'   \code{lower}, \code{upper} paths.
#' @param primary_sf sf object for admin-level extraction.
#' @param output_dirs List with output directory paths.
#' @param country_iso3 Three-letter ISO country code.
#' @param survey_year Survey year.
#' @param survey_type Survey type (e.g., "DHS").
#' @param save_rasters Logical. If TRUE, writes derived
#'   rasters to disk.
#' @param cache Logical. Reuse cached derived rasters.
#' @param mbg_draws Named list of admin-level draws for the component
#'   indicators, from \code{.run_single_mbg()}. Intervals are NA without them.
#' @param population_weighted Logical. If TRUE, weights pixels by
#'   \code{pop_rast} when it is given.
#' @param derived_pairs Named list of pairs to multiply.
#'   Each pair must have \code{csb} and \code{act} keys
#'   naming component indicators in \code{raster_paths}.
#'
#' @return A list with \code{mbg_estimates} and
#'   \code{raster_paths} for each derived indicator.
#'
#' @noRd
.compute_derived_rasters <- function(
  raster_paths,
  primary_sf,
  output_dirs,
  country_iso3,
  survey_year,
  survey_type,
  save_rasters = TRUE,
  cache = FALSE,
  pop_rast = NULL,
  mbg_draws = list(),
  population_weighted = TRUE,
  derived_pairs = list(
    eff_cm_any = list(
      csb = "csb_any", act = "act_am"
    ),
    eff_cm_public = list(
      csb = "csb_public", act = "act_pub_am"
    )
  )
) {
  result <- list(
    mbg_estimates = list(),
    mbg_draws = list(),
    raster_paths = list()
  )

  pairs <- derived_pairs

  # Draws of the product for each admin unit. The two components come from
  # separate models, so their draws can be paired. Multiplying admin-level
  # draws leaves out how the components vary together within the unit; scaling
  # to the estimate from the product raster corrects the level for that.
  .product_draws <- function(pair, estimate) {
    csb <- mbg_draws[[pair$csb]]
    act <- mbg_draws[[pair$act]]
    if (is.null(csb) || is.null(act) || !identical(dim(csb), dim(act))) {
      cli::cli_alert_warning(
        "No draws for {.val {pair$csb}} and {.val {pair$act}}; intervals for their product are NA."
      )
      return(NULL)
    }
    draws <- csb * act
    centre <- rowMeans(draws)
    scale <- ifelse(centre > 0, estimate / centre, 0)
    pmin(draws * scale, 100)
  }
  .interval_columns <- function(draws, n) {
    if (is.null(draws)) draws <- matrix(NA_real_, n, 1)
    .draws_interval(draws)
  }

  for (derived_name in names(pairs)) {
    pair <- pairs[[derived_name]]
    csb_key <- pair$csb
    act_key <- pair$act

    # Build expected paths for the derived raster (used for cache check)
    raster_base <- glue::glue(
      "{tolower(country_iso3)}_{derived_name}_mbg_{tolower(survey_type)}_{survey_year}"
    )
    expected_paths <- list(
      mean  = fs::path(output_dirs$rasters, paste0(raster_base, "_mean.tif")),
      lower = fs::path(output_dirs$rasters, paste0(raster_base, "_lower.tif")),
      upper = fs::path(output_dirs$rasters, paste0(raster_base, "_upper.tif"))
    )

    # ---- Cache: use existing derived rasters if available ----
    all_cached <- isTRUE(cache) && all(vapply(
      expected_paths, fs::file_exists, logical(1)
    ))

    if (all_cached) {
      cli::cli_alert_info(
        "Using cached derived rasters for {.val {derived_name}}"
      )

      tryCatch({
        prod_mean <- terra::rast(expected_paths$mean)

        mean_col  <- paste0(derived_name, "_mean")
        lower_col <- paste0(derived_name, "_lower")
        upper_col <- paste0(derived_name, "_upper")

        pop_col <- paste0(derived_name, "_pop")

        weights <- .population_weights(
          if (isTRUE(population_weighted)) pop_rast, prod_mean
        )
        mean_values <- .areal_mean(prod_mean, primary_sf, weights) * 100
        draws <- .product_draws(pair, mean_values)
        interval <- .interval_columns(draws, length(mean_values))
        adm_estimates <- primary_sf |>
          sf::st_drop_geometry() |>
          dplyr::mutate(
            !!mean_col := mean_values,
            !!lower_col := interval[, "lower"],
            !!upper_col := interval[, "upper"]
          )

        # Extract population totals per admin unit (if pop_rast available)
        if (!is.null(pop_rast)) {
          pop_values <- terra::extract(
            pop_rast, primary_sf, fun = sum, na.rm = TRUE
          )[[2]]
          pop_values[is.na(pop_values) | pop_values <= 0] <- NA_real_
          adm_estimates[[pop_col]] <- pop_values
        }

        result$mbg_estimates[[derived_name]] <- adm_estimates
        result$mbg_draws[[derived_name]] <- draws
        result$raster_paths[[derived_name]] <- expected_paths
        cli::cli_alert_success(
          "Derived indicator {.val {derived_name}} loaded from cache"
        )
        next
      }, error = function(e) {
        cli::cli_alert_warning(
          "Cache load failed for {derived_name}, recomputing: {e$message}"
        )
      })
    }

    # ---- Compute from component rasters ----

    # Check both component indicators exist in current run
    if (is.null(raster_paths[[csb_key]]) || is.null(raster_paths[[act_key]])) {
      next
    }

    # Verify all raster files exist
    csb_paths <- raster_paths[[csb_key]]
    act_paths <- raster_paths[[act_key]]
    all_exist <- all(
      vapply(csb_paths, fs::file_exists, logical(1)),
      vapply(act_paths, fs::file_exists, logical(1))
    )
    if (!all_exist) next

    cli::cli_alert_info("Computing derived indicator: {.val {derived_name}}")

    tryCatch({
      # Load component rasters (on 0-1 scale)
      csb_mean  <- terra::rast(csb_paths$mean)
      csb_lower <- terra::rast(csb_paths$lower)
      csb_upper <- terra::rast(csb_paths$upper)
      act_mean  <- terra::rast(act_paths$mean)
      act_lower <- terra::rast(act_paths$lower)
      act_upper <- terra::rast(act_paths$upper)

      # Multiply surfaces (both on 0-1 scale)
      prod_mean  <- csb_mean  * act_mean
      prod_lower <- csb_lower * act_lower
      prod_upper <- csb_upper * act_upper

      # Save derived rasters
      derived_raster_paths <- NULL
      if (isTRUE(save_rasters)) {
        fs::dir_create(output_dirs$rasters)
        derived_raster_paths <- expected_paths

        terra::writeRaster(prod_mean, derived_raster_paths$mean, overwrite = TRUE)
        terra::writeRaster(prod_lower, derived_raster_paths$lower, overwrite = TRUE)
        terra::writeRaster(prod_upper, derived_raster_paths$upper, overwrite = TRUE)

        for (rast_type in names(derived_raster_paths)) {
          rel_path <- .relative_path(derived_raster_paths[[rast_type]])
          cli::cli_alert_success("Saved derived raster ({rast_type}): {.file {rel_path}}")
        }
      }

      # Extract admin-level estimates (multiply by 100 for percentage)
      mean_col  <- paste0(derived_name, "_mean")
      lower_col <- paste0(derived_name, "_lower")
      upper_col <- paste0(derived_name, "_upper")
      pop_col   <- paste0(derived_name, "_pop")

      weights <- .population_weights(
        if (isTRUE(population_weighted)) pop_rast, prod_mean
      )
      mean_values <- .areal_mean(prod_mean, primary_sf, weights) * 100
      draws <- .product_draws(pair, mean_values)
      interval <- .interval_columns(draws, length(mean_values))
      adm_estimates <- primary_sf |>
        sf::st_drop_geometry() |>
        dplyr::mutate(
          !!mean_col := mean_values,
          !!lower_col := interval[, "lower"],
          !!upper_col := interval[, "upper"]
        )

      # Extract population totals per admin unit (if pop_rast available)
      if (!is.null(pop_rast)) {
        pop_values <- terra::extract(
          pop_rast, primary_sf, fun = sum, na.rm = TRUE
        )[[2]]
        pop_values[is.na(pop_values) | pop_values <= 0] <- NA_real_
        adm_estimates[[pop_col]] <- pop_values
      }

      result$mbg_estimates[[derived_name]] <- adm_estimates
      result$mbg_draws[[derived_name]] <- draws
      if (!is.null(derived_raster_paths)) {
        result$raster_paths[[derived_name]] <- derived_raster_paths
      }

      cli::cli_alert_success("Derived indicator {.val {derived_name}} complete")

    }, error = function(e) {
      cli::cli_alert_warning(
        "Failed to compute {derived_name}: {e$message}"
      )
    })
  }

  result
}


#' Aggregate Cluster Data to Administrative Level
#'
#' Spatially joins cluster-level data to admin boundaries and aggregates
#' statistics (n_tested, n_positive, n_clusters, raw proportion) per admin unit.
#'
#' @param cluster_data Named list of data.tables from calc_*_mbg functions.
#'   Each data.table should have columns: cluster_id, indicator, samplesize, x, y.
#' @param admin_sf sf object with administrative boundaries.
#' @param admin_col Name of the admin identifier column in admin_sf.
#' @param join_nearest Logical. If TRUE, assigns clusters outside all polygons
#'   to the nearest administrative unit. Default: TRUE.
#'
#' @return A tibble with one row per admin unit and columns for each indicator:
#'   - n_tested_{indicator}: Total sample size
#'   - n_pos_{indicator}: Total positive count
#'   - n_clusters_{indicator}: Number of clusters
#'   - {indicator}_raw: Raw proportion (n_pos / n_tested)
#'
#' @noRd
.aggregate_cluster_to_admin <- function(
  cluster_data,
  admin_sf,
  admin_col = "adm2",
  join_nearest = TRUE
) {
  if (is.null(cluster_data) || length(cluster_data) == 0) {
    return(NULL)
  }

  # Ensure admin_sf is valid
  if (!inherits(admin_sf, "sf")) {
    cli::cli_alert_warning("admin_sf is not an sf object - skipping cluster aggregation")
    return(NULL)
  }

  # Check admin_col exists
 if (!admin_col %in% names(admin_sf)) {
    cli::cli_alert_warning(
      "Column '{admin_col}' not found in admin_sf - skipping cluster aggregation"
    )
    return(NULL)
  }

  # Initialize result with admin identifiers
  result <- admin_sf |>
    sf::st_drop_geometry() |>
    dplyr::select(dplyr::all_of(admin_col)) |>
    dplyr::distinct() |>
    tibble::as_tibble()

  # Process each indicator
  for (ind_name in names(cluster_data)) {
    cluster_dt <- cluster_data[[ind_name]]

    if (is.null(cluster_dt) || nrow(cluster_dt) == 0) {
      next
    }

    # Check required columns
    required_cols <- c("x", "y", "indicator", "samplesize")
    if (!all(required_cols %in% names(cluster_dt))) {
      cli::cli_alert_warning(
        "Cluster data for '{ind_name}' missing required columns - skipping"
      )
      next
    }

    # Convert to sf
    cluster_sf <- cluster_dt |>
      tibble::as_tibble() |>
      dplyr::filter(!is.na(x), !is.na(y), x != 0, y != 0) |>
      sf::st_as_sf(coords = c("x", "y"), crs = 4326, remove = FALSE)

    # Transform to match admin CRS
    admin_crs <- sf::st_crs(admin_sf)
    if (!is.na(admin_crs)) {
      cluster_sf <- sf::st_transform(cluster_sf, admin_crs)
    }

    # Spatial join
    joined <- sf::st_join(
      cluster_sf,
      admin_sf |> dplyr::select(dplyr::all_of(admin_col)),
      join = sf::st_within,
      left = TRUE
    )

    # Handle unmatched clusters
    if (join_nearest) {
      unmatched <- is.na(joined[[admin_col]])
      if (any(unmatched)) {
        nearest_idx <- sf::st_nearest_feature(
          joined[unmatched, ],
          admin_sf
        )
        joined[[admin_col]][unmatched] <- admin_sf[[admin_col]][nearest_idx]
      }
    }

    # Aggregate by admin unit
    joined_df <- sf::st_drop_geometry(joined)

    # U5MR uses "per 1,000" units (epidemiological standard)
    multiplier <- .mbg_indicator_multiplier(ind_name)

    agg <- joined_df |>
      dplyr::filter(!is.na(.data[[admin_col]])) |>
      dplyr::group_by(dplyr::across(dplyr::all_of(admin_col))) |>
      dplyr::summarise(
        n_tested = sum(samplesize, na.rm = TRUE),
        n_pos = sum(indicator, na.rm = TRUE),
        n_clusters = dplyr::n(),
        .groups = "drop"
      ) |>
      dplyr::mutate(
        raw_prop = dplyr::if_else(
          n_tested > 0,
          round(n_pos / n_tested * multiplier, 2),
          NA_real_
        )
      )

    # Rename columns with indicator name
    full_name <- ind_name

    agg <- agg |>
      dplyr::rename(
        !!paste0("n_tested_", full_name) := n_tested,
        !!paste0("n_pos_", full_name) := n_pos,
        !!paste0("n_clusters_", full_name) := n_clusters,
        !!paste0(full_name, "_raw") := raw_prop
      )

    # Merge into result
    result <- result |>
      dplyr::left_join(agg, by = admin_col)
  }

  result
}


#' Normalize CSB sector MBG estimates to a mutually-exclusive partition
#'
#' When \code{csb_priority_method} is anything other than \code{"all"},
#' \code{csb_public + csb_private + csb_none} is guaranteed to equal the
#' total sample size at the cluster level. Independent MBG binomial models
#' for the three sectors do not preserve that constraint after
#' logit-transform, spatial smoothing and population-weighted aggregation,
#' so their admin-level posterior means typically sum to a value different
#' from 1. This helper rescales the three sector estimates so they sum to 1
#' per admin unit and derives \code{csb_any} as \code{1 - csb_none} for
#' consistency. Lower/upper credible bounds are rescaled by the same
#' per-row factor to preserve the relative uncertainty. Numerators are
#' recomputed from the rescaled means when population columns are present.
#'
#' @param mbg_estimates Named list of admin-level estimate tibbles keyed by
#'   indicator code. Each tibble is expected to contain at least
#'   \code{primary_col} and \code{<ind>_mean}; optionally \code{_lower},
#'   \code{_upper}, \code{_pop}.
#' @param primary_col Character scalar, name of the admin join column
#'   (\code{"adm2"} or \code{"adm3"}).
#' @param sector_names Optional character vector of length 3 naming the
#'   three indicator codes that form the partition. Defaults to the
#'   built-in CSB sectors \code{c("csb_public", "csb_private", "csb_none")}
#'   for backward compatibility. Pass the derived names from a
#'   \code{custom_csb_indicator} (e.g.
#'   \code{c("foo_dhis", "foo_nondhis", "foo_untreat")}) to rescale a
#'   user-defined partition.
#' @param any_name Optional character scalar naming a complementary
#'   "any" indicator to be derived as \code{1 - <none>} (where
#'   \code{<none>} is \code{sector_names[3]}). Pass NULL to skip the
#'   derivation step (custom partitions do not have an "any" complement).
#'
#' @return Modified \code{mbg_estimates} list with rescaled entries.
#' @noRd
.normalize_csb_mbg_estimates <- function(mbg_estimates,
                                         primary_col,
                                         sector_names = c(
                                           "csb_public",
                                           "csb_private",
                                           "csb_none"
                                         ),
                                         any_name = "csb_any") {
  if (length(sector_names) != 3L) {
    cli::cli_abort(
      "`sector_names` must be a length-3 character vector."
    )
  }
  if (!all(sector_names %in% names(mbg_estimates))) {
    return(mbg_estimates)
  }

  # Build a combined table of the three sector means joined by primary_col.
  mean_cols <- paste0(sector_names, "_mean")
  joined <- NULL
  for (i in seq_along(sector_names)) {
    ind <- sector_names[i]
    est <- mbg_estimates[[ind]]
    if (is.null(est) || nrow(est) == 0) return(mbg_estimates)
    if (!all(c(primary_col, mean_cols[i]) %in% names(est))) {
      return(mbg_estimates)
    }
    part <- est |>
      dplyr::select(dplyr::all_of(c(primary_col, mean_cols[i])))
    joined <- if (is.null(joined)) part else
      dplyr::full_join(joined, part, by = primary_col)
  }

  # Determine the indicator multiplier (CSB indicators use 100 -> means are
  # stored on the [0, 100] percentage scale). Target per-admin sum for the
  # three sectors is therefore `multiplier` (i.e. 100 for percentages).
  multiplier <- tryCatch(
    .mbg_indicator_multiplier(sector_names[1]),
    error = function(e) 100
  )

  # Per-admin rescaling factor: multiplier / (s1 + s2 + s3).
  # Guard against zero / NA sums (fall back to no rescaling: factor = 1).
  csb_sum <- joined[[mean_cols[1]]] +
    joined[[mean_cols[2]]] +
    joined[[mean_cols[3]]]
  csb_factor <- ifelse(
    is.na(csb_sum) | csb_sum <= 0, 1, multiplier / csb_sum
  )
  factor_tbl <- tibble::tibble(
    !!primary_col := joined[[primary_col]],
    csb_factor_tmp = csb_factor
  )

  rescale_est <- function(est, ind_name) {
    if (is.null(est) || nrow(est) == 0) return(est)
    est <- dplyr::left_join(est, factor_tbl, by = primary_col)
    est$csb_factor_tmp <- ifelse(
      is.na(est$csb_factor_tmp), 1, est$csb_factor_tmp
    )
    cols <- c(
      paste0(ind_name, "_mean"),
      paste0(ind_name, "_lower"),
      paste0(ind_name, "_upper")
    )
    for (col in cols) {
      if (col %in% names(est)) {
        est[[col]] <- pmin(
          pmax(est[[col]] * est$csb_factor_tmp, 0), multiplier
        )
      }
    }
    # Numerator is recomputed downstream in .build_final_dataset from
    # the (now rescaled) mean column and the population column, so no
    # further change is needed here.
    est$csb_factor_tmp <- NULL
    est
  }

  for (ind in sector_names) {
    mbg_estimates[[ind]] <- rescale_est(mbg_estimates[[ind]], ind)
  }

  # Derive <any_name> = 1 - <none-like> (third sector) for consistency
  # with the new partition. Built-in CSB partition uses csb_any/csb_none;
  # custom partitions skip this (any_name = NULL).
  none_ind <- sector_names[3]
  none_mean_col  <- paste0(none_ind, "_mean")
  none_lower_col <- paste0(none_ind, "_lower")
  none_upper_col <- paste0(none_ind, "_upper")

  if (!is.null(any_name) &&
      any_name %in% names(mbg_estimates) &&
      !is.null(mbg_estimates[[none_ind]])) {
    none_est <- mbg_estimates[[none_ind]]
    any_est  <- mbg_estimates[[any_name]]
    any_mean_col  <- paste0(any_name, "_mean")
    any_lower_col <- paste0(any_name, "_lower")
    any_upper_col <- paste0(any_name, "_upper")

    if (!is.null(any_est) && nrow(any_est) > 0 &&
        all(c(primary_col, none_mean_col) %in% names(none_est))) {

      none_lookup <- none_est |>
        dplyr::select(dplyr::all_of(c(primary_col, none_mean_col)))
      if (none_lower_col %in% names(none_est)) {
        none_lookup[[none_lower_col]] <- none_est[[none_lower_col]]
      }
      if (none_upper_col %in% names(none_est)) {
        none_lookup[[none_upper_col]] <- none_est[[none_upper_col]]
      }

      any_est <- any_est |>
        dplyr::left_join(none_lookup, by = primary_col, suffix = c("", ".none"))

      if (any_mean_col %in% names(any_est)) {
        any_est[[any_mean_col]] <- pmin(
          pmax(multiplier - any_est[[none_mean_col]], 0), multiplier
        )
      }
      # Lower bound of any = multiplier - upper bound of none (and vice
      # versa), so swap when both are available. Guard against missing
      # columns.
      if (any_lower_col %in% names(any_est) &&
          none_upper_col %in% names(any_est)) {
        any_est[[any_lower_col]] <- pmin(
          pmax(multiplier - any_est[[none_upper_col]], 0), multiplier
        )
      }
      if (any_upper_col %in% names(any_est) &&
          none_lower_col %in% names(any_est)) {
        any_est[[any_upper_col]] <- pmin(
          pmax(multiplier - any_est[[none_lower_col]], 0), multiplier
        )
      }

      drop_cols <- intersect(
        c(none_mean_col, none_lower_col, none_upper_col),
        names(any_est)
      )
      if (length(drop_cols) > 0) {
        any_est <- dplyr::select(any_est, -dplyr::all_of(drop_cols))
      }

      mbg_estimates[[any_name]] <- any_est
    }
  }

  mbg_estimates
}


#' Build Final Dataset (Long Format)
#'
#' Converts wide-format MBG estimates and cluster data into a long-format
#' list of tibbles matching the DHS output structure: one row per indicator
#' per admin unit, with standard columns (survey_id, iso3, iso2, type,
#' geo_source, point, ci_l, ci_u, numerator, denominator,
#' survey_numerator, survey_denominator, n_survey_clusters,
#' indicator, indicator_code, numerator_description,
#' denominator_description).
#'
#' @return Named list with `adm0`, `adm1`, and `adm2` (or `adm3`) tibbles.
#' @noRd
.build_final_dataset <- function(
  adm2_sf,
  mbg_estimates,
  cluster_data,
  survey_year,
  survey_type = "DHS",
  country_iso3 = NULL,
  country_iso2 = NULL,
  adm3_sf = NULL,
  aggregation_level = "adm2",
  cluster_interview_months = NULL,
  csb_priority_method = "all",
  custom_csb_indicator = NULL,
  mbg_draws = list()
) {
  # Estimates before any rescaling, to rescale the draws in the same way
  raw_estimates <- mbg_estimates
  base_sf <- if (aggregation_level == "adm3") adm3_sf else adm2_sf
  primary_col <- if (aggregation_level == "adm3") "adm3" else "adm2"

  # ---- Normalize CSB sector estimates to a mutually-exclusive partition ----
  #
  # Independent MBG binomial models for csb_public, csb_private and csb_none are
  # fit on logit-GP scales and aggregated to admin level independently. Even
  # when cluster-level counts satisfy pub + priv + none == N (guaranteed by
  # csb_priority_method %in% c("first", "public", "private")), the smoothed
  # posterior means do not sum to 1 after spatial prediction and population
  # weighting. Rescale them here so the exported estimates respect the
  # mutually-exclusive partition the user requested.
  if (!identical(csb_priority_method, "all")) {
    sector_inds <- c("csb_public", "csb_private", "csb_none")
    csb_present_any <- any(sector_inds %in% names(mbg_estimates))
    csb_present_all <- all(sector_inds %in% names(mbg_estimates))
    if (csb_present_all) {
      cli::cli_alert_info(
        paste0(
          "Rescaling MBG csb_public/csb_private/csb_none to sum to 100% ",
          "per {.val {primary_col}} (csb_priority_method = ",
          "{.val {csb_priority_method}}); csb_any set to ",
          "100% - csb_none."
        )
      )
    } else if (csb_present_any) {
      missing_sectors <- setdiff(sector_inds, names(mbg_estimates))
      cli::cli_alert_warning(
        paste0(
          "csb_priority_method = {.val {csb_priority_method}} requires all ",
          "three sector indicators (csb_public, csb_private, csb_none) to ",
          "rescale to 100%. Missing: {.val {missing_sectors}}. ",
          "Sector normalisation skipped."
        )
      )
    }
    mbg_estimates <- .normalize_csb_mbg_estimates(mbg_estimates, primary_col)
  }

  # ---- Normalize custom CSB partition (always mutually exclusive) ----
  #
  # The custom partition <name>_dhis / <name>_nondhis / <name>_untreat is
  # constructed at the child level so cluster-level counts always satisfy
  # dhis + nondhis + untreat == N. As with the built-in CSB partition,
  # independent MBG models do not preserve this constraint after spatial
  # smoothing and population-weighted aggregation, so rescale to 100%.
  if (!is.null(custom_csb_indicator)) {
    custom_codes <- .custom_csb_indicator_names(custom_csb_indicator)
    if (all(custom_codes %in% names(mbg_estimates))) {
      cli::cli_alert_info(
        paste0(
          "Rescaling custom CSB partition {.val {custom_codes}} to sum ",
          "to 100% per {.val {primary_col}}."
        )
      )
      mbg_estimates <- .normalize_csb_mbg_estimates(
        mbg_estimates,
        primary_col,
        sector_names = custom_codes,
        any_name = NULL
      )
    } else if (any(custom_codes %in% names(mbg_estimates))) {
      missing_custom <- setdiff(custom_codes, names(mbg_estimates))
      cli::cli_alert_warning(
        paste0(
          "Custom CSB partition rescaling requires all three derived ",
          "indicators ({.val {custom_codes}}). Missing: ",
          "{.val {missing_custom}}. Custom normalisation skipped."
        )
      )
    }
  }

  # Give the draws the same rescaling as the estimates
  .rescale_draws <- function(ind_name) {
    draws <- mbg_draws[[ind_name]]
    mean_col <- paste0(ind_name, "_mean")
    old <- raw_estimates[[ind_name]][[mean_col]]
    new <- mbg_estimates[[ind_name]][[mean_col]]
    if (is.null(draws) || identical(old, new)) return(draws)
    if (length(new) != nrow(draws)) return(NULL)
    multiplier <- .mbg_indicator_multiplier(
      ind_name, custom_csb_indicator = custom_csb_indicator
    )
    pmin(draws * ifelse(old > 0, new / old, 0), multiplier)
  }
  any_rescaled <- !identical(
    raw_estimates[["csb_any"]], mbg_estimates[["csb_any"]]
  )
  mbg_draws <- stats::setNames(
    lapply(names(mbg_draws), .rescale_draws), names(mbg_draws)
  )
  # csb_any was replaced by 100% - csb_none, so its draws are too
  if (any_rescaled && !is.null(mbg_draws[["csb_none"]])) {
    mbg_draws[["csb_any"]] <-
      .mbg_indicator_multiplier("csb_none") - mbg_draws[["csb_none"]]
  }

  # ---- Resolve admin column names in shapefile ----

  admin_df <- base_sf |>
    sf::st_drop_geometry() |>
    tibble::as_tibble()

  # Discover standard admin columns if missing
  .find_col <- function(df, target, candidates) {
    if (target %in% names(df)) return(df)
    for (col in candidates) {
      if (col %in% names(df)) {
        df[[target]] <- df[[col]]
        return(df)
      }
    }
    df
  }

  admin_df <- .find_col(admin_df, "adm0", c("ADM0_NAME", "ADMIN0", "country", "Country", "NAME_0"))
  admin_df <- .find_col(admin_df, "adm1", c("ADM1_NAME", "ADMIN1", "province", "Province", "NAME_1", "region", "Region"))
  admin_df <- .find_col(admin_df, "adm2", c("ADM2_NAME", "ADMIN2", "district", "District", "NAME_2"))

  if (aggregation_level == "adm3") {
    admin_df <- .find_col(admin_df, "adm3", c("ADM3_NAME", "ADMIN3", "commune", "Commune", "NAME_3", "subdistrict", "Subdistrict", "ward", "Ward"))
  }

  # Build admin hierarchy lookup (primary_col -> adm0, adm1, ...)
  admin_cols <- c("adm0", "adm1", "adm2")
  if (aggregation_level == "adm3") admin_cols <- c(admin_cols, "adm3")
  admin_cols <- intersect(admin_cols, names(admin_df))
  admin_lookup <- admin_df |>
    dplyr::select(dplyr::all_of(admin_cols)) |>
    dplyr::distinct()

  # ---- Aggregate cluster data to primary admin level (long format) ----

  cluster_counts <- NULL
  if (!is.null(cluster_data) && length(cluster_data) > 0) {
    cluster_data_for_agg <- cluster_data[
      !grepl("^pfpr_combined_", names(cluster_data))
    ]

    cluster_rows <- list()
    for (ind_name in names(cluster_data_for_agg)) {
      dt <- cluster_data_for_agg[[ind_name]]
      if (is.null(dt) || nrow(dt) == 0) next
      if (!all(c("x", "y", "indicator", "samplesize") %in% names(dt))) next

      # Spatial join clusters to admin polygons
      cluster_sf <- dt |>
        tibble::as_tibble() |>
        dplyr::filter(!is.na(x), !is.na(y), x != 0, y != 0) |>
        sf::st_as_sf(coords = c("x", "y"), crs = 4326, remove = FALSE)

      admin_crs <- sf::st_crs(base_sf)
      if (!is.na(admin_crs)) {
        cluster_sf <- sf::st_transform(cluster_sf, admin_crs)
      }

      joined <- sf::st_join(
        cluster_sf,
        base_sf |> dplyr::select(dplyr::all_of(primary_col)),
        join = sf::st_within,
        left = TRUE
      )

      # Snap unmatched clusters to nearest polygon
      unmatched <- is.na(joined[[primary_col]])
      if (any(unmatched)) {
        nearest_idx <- sf::st_nearest_feature(joined[unmatched, ], base_sf)
        joined[[primary_col]][unmatched] <- base_sf[[primary_col]][nearest_idx]
      }

      agg <- sf::st_drop_geometry(joined) |>
        dplyr::filter(!is.na(.data[[primary_col]])) |>
        dplyr::group_by(dplyr::across(dplyr::all_of(primary_col))) |>
        dplyr::summarise(
          numerator = sum(indicator, na.rm = TRUE),
          denominator = sum(samplesize, na.rm = TRUE),
          n_clusters = dplyr::n(),
          .groups = "drop"
        ) |>
        dplyr::mutate(indicator_code = ind_name)

      cluster_rows[[ind_name]] <- agg
    }

    if (length(cluster_rows) > 0) {
      cluster_counts <- dplyr::bind_rows(cluster_rows)
    }
  }

  # ---- Median interview month per admin unit ----

  month_lookup <- NULL
  if (!is.null(cluster_interview_months) && nrow(cluster_interview_months) > 0) {
    # Determine parent column for gap-filling missing median months
    parent_col <- if (primary_col == "adm3") {
      "adm2"
    } else if (primary_col == "adm2") {
      "adm1"
    } else {
      NULL
    }
    month_lookup <- .aggregate_interview_month_to_admin(
      cluster_months = cluster_interview_months,
      admin_sf = base_sf,
      admin_col = primary_col,
      parent_col = parent_col
    )
  }

  # ---- Build long-format rows for each indicator ----

  survey_id <- paste0(toupper(country_iso2), survey_year, toupper(survey_type))
  iso3_upper <- toupper(country_iso3)
  iso2_upper <- toupper(country_iso2)

  indicator_rows <- list()

  for (ind_name in names(mbg_estimates)) {
    est <- mbg_estimates[[ind_name]]
    if (is.null(est) || nrow(est) == 0) next

    mean_col <- paste0(ind_name, "_mean")
    lower_col <- paste0(ind_name, "_lower")
    upper_col <- paste0(ind_name, "_upper")
    pop_col <- paste0(ind_name, "_pop")
    if (!mean_col %in% names(est)) next

    # Columns to carry forward (pop_col only if present)
    select_cols <- c(primary_col, mean_col, lower_col, upper_col)
    has_pop <- pop_col %in% names(est)
    if (has_pop) select_cols <- c(select_cols, pop_col)

    # Pivot from wide to long (metadata joined from dhs_dictionary() later)
    ind_df <- est |>
      dplyr::select(dplyr::all_of(select_cols)) |>
      dplyr::rename(
        point = dplyr::all_of(mean_col),
        ci_l  = dplyr::all_of(lower_col),
        ci_u  = dplyr::all_of(upper_col)
      ) |>
      dplyr::mutate(
        indicator_code = ind_name,
        .draw_row = dplyr::row_number()
      )

    # Population-based numerator/denominator (every district gets values)
    if (has_pop) {
      multiplier <- .mbg_indicator_multiplier(
        ind_name, custom_csb_indicator = custom_csb_indicator
      )
      ind_df <- ind_df |>
        dplyr::mutate(
          denominator = as.integer(round(.data[[pop_col]])),
          numerator   = as.integer(round(point / multiplier * .data[[pop_col]]))
        ) |>
        dplyr::select(-dplyr::all_of(pop_col))
    } else if (!is.null(cluster_counts)) {
      # Fallback: cluster-based counts (indicators without population column)
      ind_counts <- cluster_counts |>
        dplyr::filter(indicator_code == ind_name) |>
        dplyr::select(dplyr::all_of(primary_col), numerator, denominator)
      if (nrow(ind_counts) > 0) {
        ind_df <- ind_df |>
          dplyr::left_join(ind_counts, by = primary_col)
      }
    }

    # Ensure numerator/denominator columns exist
    if (!"numerator" %in% names(ind_df)) {
      ind_df$numerator <- NA_integer_
    }
    if (!"denominator" %in% names(ind_df)) {
      ind_df$denominator <- NA_integer_
    }

    # Join raw survey cluster counts (NA for districts without clusters)
    if (!is.null(cluster_counts)) {
      ind_counts <- cluster_counts |>
        dplyr::filter(indicator_code == ind_name) |>
        dplyr::select(
          dplyr::all_of(primary_col),
          survey_numerator = numerator,
          survey_denominator = denominator,
          n_survey_clusters = n_clusters
        )
      if (nrow(ind_counts) > 0) {
        ind_df <- ind_df |>
          dplyr::left_join(ind_counts, by = primary_col)
      }
    }
    if (!"survey_numerator" %in% names(ind_df)) {
      ind_df$survey_numerator <- NA_integer_
    }
    if (!"survey_denominator" %in% names(ind_df)) {
      ind_df$survey_denominator <- NA_integer_
    }
    if (!"n_survey_clusters" %in% names(ind_df)) {
      ind_df$n_survey_clusters <- NA_integer_
    }

    indicator_rows[[ind_name]] <- ind_df
  }

  if (length(indicator_rows) == 0) {
    out <- list(adm0 = tibble::tibble(), adm1 = tibble::tibble())
    if (aggregation_level == "adm3") {
      out$adm2 <- tibble::tibble()
    }
    out[[primary_col]] <- tibble::tibble()
    return(out)
  }

  # Stack all indicators at primary admin level
  primary_long <- dplyr::bind_rows(indicator_rows)

  # Join admin hierarchy
  primary_long <- primary_long |>
    dplyr::left_join(admin_lookup, by = primary_col)

  # Join median survey month
  if (!is.null(month_lookup) && nrow(month_lookup) > 0) {
    primary_long <- primary_long |>
      dplyr::left_join(month_lookup, by = primary_col)
  }

  # Add metadata columns
  primary_long <- primary_long |>
    dplyr::mutate(
      survey_id   = survey_id,
      iso3        = iso3_upper,
      iso2        = iso2_upper,
      survey_type = survey_type,
      survey_year = as.integer(survey_year),
      type        = "mbg",
      geo_source  = "gps"
    )

  # ---- Build adm1 and adm0 by aggregation ----

  meta_cols <- c("survey_id", "iso3", "iso2", "survey_type", "survey_year",
                 "type", "geo_source")
  desc_cols <- c("indicator_code")

  # Weighted mean that falls back to simple mean when all weights are NA
  .safe_wmean <- function(x, w) {
    valid <- !is.na(x) & !is.na(w)
    if (any(valid)) {
      stats::weighted.mean(x[valid], w[valid])
    } else if (any(!is.na(x))) {
      mean(x, na.rm = TRUE)
    } else {
      NA_real_
    }
  }

  has_month <- "median_survey_month" %in% names(primary_long)

  no_draws <- setdiff(
    unique(primary_long$indicator_code[primary_long$ci_u > 0]),
    names(Filter(Negate(is.null), mbg_draws))
  )
  no_draws <- no_draws[!is.na(no_draws)]
  if (length(no_draws) > 0) {
    cli::cli_alert_warning(
      "No posterior draws for {.val {no_draws}}; regional and national intervals are NA."
    )
  }

  # Population-weighted mean of primary-level estimates. The interval comes from
  # the same weighted mean of the draws, not from averaging the bounds.
  .roll_up <- function(group_cols) {
    primary_long |>
      dplyr::group_by(
        dplyr::across(dplyr::all_of(c(meta_cols, group_cols, desc_cols)))
      ) |>
      dplyr::summarise(
        .interval = list(.group_interval(
          mbg_draws[[indicator_code[1]]], .draw_row,
          point, denominator, ci_l, ci_u
        )),
        point       = .safe_wmean(point, denominator),
        ci_l        = .interval[[1]][1],
        ci_u        = .interval[[1]][2],
        numerator   = sum(numerator, na.rm = TRUE),
        denominator = sum(denominator, na.rm = TRUE),
        survey_numerator   = sum(survey_numerator, na.rm = TRUE),
        survey_denominator = sum(survey_denominator, na.rm = TRUE),
        n_survey_clusters  = sum(n_survey_clusters, na.rm = TRUE),
        median_survey_month = if (has_month) {
          as.integer(stats::median(median_survey_month, na.rm = TRUE))
        } else {
          NA_integer_
        },
        .groups = "drop"
      ) |>
      dplyr::select(-".interval")
  }

  adm1_long <- .roll_up(c("adm0", "adm1"))

  # adm2: built only when the primary level is finer than adm2. Without
  # it, an adm3 run returns adm0, adm1 and adm3 and silently drops the
  # district level, which is where most programme decisions are made.
  adm2_long <- NULL
  if (aggregation_level == "adm3" && "adm2" %in% names(primary_long)) {
    adm2_long <- .roll_up(c("adm0", "adm1", "adm2"))
  }

  adm0_long <- .roll_up("adm0")
  primary_long$.draw_row <- NULL

  # ---- Join indicator metadata from dhs_dictionary() ----
  #
  # The static dictionary plus runtime custom-CSB rows carry the full set
  # of per-indicator metadata (numerator_code, dhs_variables, calc
  # function, eligibility, ...). For backwards compatibility we still
  # surface `indicator` (= indicator_title) plus the long descriptions
  # used by the column-order helper, and we additionally surface the
  # traceability columns when they are available so custom CSB
  # indicators export the exact user-supplied variable list per row.

  dict <- dhs_dictionary() |>
    dplyr::select(
      indicator_code,
      indicator = indicator_title,
      numerator_description,
      denominator_description,
      dplyr::any_of(c(
        "numerator_code", "denominator_code",
        "dhs_variables", "calc_function", "eligibility"
      ))
    ) |>
    dplyr::distinct(indicator_code, .keep_all = TRUE)

  # Bind on runtime metadata for custom CSB indicators (kept out of the
  # public dictionary API but labeled in pipeline output). The custom
  # rows carry per-indicator user-supplied variable lists in
  # `numerator_description` and `dhs_variables` for full traceability.
  if (!is.null(custom_csb_indicator)) {
    custom_dict <- .custom_csb_dictionary_rows(custom_csb_indicator) |>
      dplyr::select(
        indicator_code,
        indicator = indicator_title,
        numerator_description,
        denominator_description,
        dplyr::any_of(c(
          "numerator_code", "denominator_code",
          "dhs_variables", "calc_function", "eligibility"
        ))
      )
    if (nrow(custom_dict) > 0) {
      dict <- dplyr::bind_rows(dict, custom_dict) |>
        dplyr::distinct(indicator_code, .keep_all = TRUE)
    }
  }

  .join_dict <- function(df) {
    dplyr::left_join(df, dict, by = "indicator_code")
  }

  primary_long <- .join_dict(primary_long)
  adm1_long    <- .join_dict(adm1_long)
  adm0_long    <- .join_dict(adm0_long)

  if (!is.null(adm2_long)) {
    adm2_long <- .join_dict(adm2_long)
  }

  # ---- Join eligibility notes from indicator meta ----

  all_ind_codes <- unique(c(
    primary_long$indicator_code,
    adm1_long$indicator_code,
    adm0_long$indicator_code
  ))

  elig_lookup <- tibble::tibble(
    indicator_code    = all_ind_codes,
    notes = vapply(all_ind_codes, .mbg_eligibility_notes, character(1))
  )

  .join_elig <- function(df) {
    dplyr::left_join(df, elig_lookup, by = "indicator_code")
  }

  primary_long <- .join_elig(primary_long)
  adm1_long    <- .join_elig(adm1_long)
  adm0_long    <- .join_elig(adm0_long)

  if (!is.null(adm2_long)) {
    adm2_long <- .join_elig(adm2_long)
  }

  # ---- Standardise column order (matching DHS output) ----

  .order_cols <- function(df, admin_cols) {
    col_order <- c(
      "survey_id", "iso3", "iso2", "survey_type", "survey_year",
      "median_survey_month",
      "adm0", admin_cols,
      "indicator", "indicator_code",
      "type", "geo_source",
      "point", "ci_l", "ci_u",
      "numerator", "denominator",
      "survey_numerator", "survey_denominator", "n_survey_clusters",
      # Traceability columns (only present when the dictionary surfaces
      # them, e.g. for custom CSB indicators with user-supplied vars).
      "numerator_code", "numerator_description",
      "denominator_code", "denominator_description",
      "dhs_variables", "calc_function", "eligibility",
      "notes"
    )
    extra <- setdiff(names(df), col_order)
    present <- intersect(c(col_order, extra), names(df))
    df |> dplyr::select(dplyr::all_of(present))
  }

  primary_admin_cols <- if (aggregation_level == "adm3") {
    c("adm1", "adm2", "adm3")
  } else {
    c("adm1", "adm2")
  }

  out <- list(
    adm0 = .order_cols(adm0_long, character(0)),
    adm1 = .order_cols(adm1_long, "adm1")
  )

  if (!is.null(adm2_long)) {
    out$adm2 <- .order_cols(adm2_long, c("adm1", "adm2"))
  }

  out[[primary_col]] <- .order_cols(primary_long, primary_admin_cols)

  out
}


#' Validate Raster Paths
#'
#' Validates that population raster paths exist and warns about country code mismatches.
#'
#' @param raster_input Raster input (list of paths, single path, or SpatRaster).
#' @param country_iso3 Expected country ISO3 code.
#' @param arg_name Name of the argument for error messages.
#'
#' @noRd
.validate_raster_paths <- function(raster_input, country_iso3, arg_name) {
  iso3_lower <- tolower(country_iso3)

  # Case 1: Already a SpatRaster - nothing to validate
  if (inherits(raster_input, "SpatRaster")) {
    return(invisible(TRUE))
  }

  # Case 2: Named list of paths
  if (is.list(raster_input) && !is.null(names(raster_input))) {
    for (year in names(raster_input)) {
      path <- raster_input[[year]]
      if (is.character(path) && length(path) == 1) {
        .validate_single_raster_path(path, iso3_lower, arg_name, year)
      }
    }
    return(invisible(TRUE))
  }

  # Case 3: Single file path
  if (is.character(raster_input) && length(raster_input) == 1) {
    .validate_single_raster_path(raster_input, iso3_lower, arg_name, NULL)
    return(invisible(TRUE))
  }

  # Unknown format - will be caught later by .load_raster_for_year
  invisible(TRUE)
}


#' Validate Single Raster Path
#'
#' @noRd
.validate_single_raster_path <- function(path, iso3_lower, arg_name, year) {
  # Check file exists
  if (!file.exists(path)) {
    year_msg <- if (!is.null(year)) glue::glue(" for year {year}") else ""
    cli::cli_abort(c(
      "Population raster file not found{year_msg}",
      "x" = "Path: {.path {path}}",
      "i" = "Check that {.arg {arg_name}} paths are correct"
    ))
  }

  # Check for country code mismatch in filename
  filename <- tolower(basename(path))

  # Common country code patterns in WorldPop filenames
  # e.g., "bfa_ppp_2010.tif", "bdi_total_00_04_2010.tif"
  country_pattern <- "^([a-z]{3})_"
  match <- regmatches(filename, regexpr(country_pattern, filename))

  if (length(match) > 0 && nchar(match) >= 3) {
    file_iso3 <- substr(match, 1, 3)
    if (file_iso3 != iso3_lower) {
      cli::cli_abort(c(
        "Country code mismatch in population raster filename",
        "x" = "Expected: {.val {toupper(iso3_lower)}} but file has: {.val {toupper(file_iso3)}}",
        "i" = "File: {.file {basename(path)}}",
        "i" = "Check that {.arg {arg_name}} uses the correct country's rasters"
      ))
    }
  }

  invisible(TRUE)
}


#' Load Raster for Year
#'
#' Helper to load a raster for a specific year from various input formats.
#'
#' @param raster_input Can be:
#'   - Named list with years as names (e.g., list("2019" = "path.tif"))
#'   - Single file path (string)
#'   - Already-loaded SpatRaster object
#' @param target_year The survey year to load raster for.
#' @param label Label for CLI messages (e.g., "total population").
#'
#' @return A SpatRaster object.
#'
#' @noRd
.load_raster_for_year <- function(raster_input, target_year, label = "raster",
                                  verbose = TRUE) {
  target_year_char <- as.character(target_year)

  # Case 1: Already a SpatRaster
 if (inherits(raster_input, "SpatRaster")) {
    if (verbose) cli::cli_alert_success("Using pre-loaded {label} raster")
    return(raster_input)
  }

  # Case 2: Named list with years
  if (is.list(raster_input) && !is.null(names(raster_input))) {
    available_years <- as.integer(names(raster_input))

    # Find exact match or closest year
    if (target_year_char %in% names(raster_input)) {
      selected_year <- target_year_char
    } else {
      # Find closest available year
      year_diff <- abs(available_years - target_year)
      closest_year <- available_years[which.min(year_diff)]
      selected_year <- as.character(closest_year)
      cli::cli_alert_warning(
        "No {label} raster for {target_year}, using closest: {closest_year}"
      )
    }

    raster_path <- raster_input[[selected_year]]

    # Handle if the list value is already a SpatRaster
    if (inherits(raster_path, "SpatRaster")) {
      if (verbose) {
        cli::cli_alert_success(
          "Using pre-loaded {label} raster for {selected_year}"
        )
      }
      return(raster_path)
    }

    # Otherwise load from path
    if (!file.exists(raster_path)) {
      cli::cli_abort(
        "{label} raster file not found: {.path {raster_path}}"
      )
    }
    if (verbose) {
      cli::cli_alert_success(
        "Loading {label} raster ({selected_year}): {.file {basename(raster_path)}}"
      )
    }
    return(terra::rast(raster_path))
  }

  # Case 3: Single file path
  if (is.character(raster_input) && length(raster_input) == 1) {
    if (!file.exists(raster_input)) {
      cli::cli_abort("{label} raster file not found: {.path {raster_input}}")
    }
    if (verbose) {
      cli::cli_alert_success(
        "Loading {label} raster: {.file {basename(raster_input)}}"
      )
    }
    return(terra::rast(raster_input))
  }

  cli::cli_abort(
    c(
      "Invalid {label} raster input",
      "i" = "Expected one of:",
      "*" = "Named list: list('2019' = 'path/pop_2019.tif', '2020' = ...)",
      "*" = "Single file path (string)",
      "*" = "SpatRaster object",
      "i" = "Received: {class(raster_input)[1]}"
    )
  )
}


#' Get DHS Country Code from ISO3
#'
#' Converts an ISO3 country code to the DHS two-letter country code.
#'
#' @param iso3 Three-letter ISO country code (case-insensitive).
#'
#' @return Two-letter DHS country code.
#'
#' @details
#' Uses the `countrycode` package to convert ISO3 to DHS codes.
#' DHS codes are specific to the DHS program and don't always match
#' ISO2 codes (e.g., Burundi is "BU" in DHS but "BI" in ISO2).
#'
#' @noRd
.get_dhs_country_code <- function(iso3) {
  .check_pkg(
    "countrycode",
    reason = "to derive DHS country code in `.get_dhs_country_code()` (or pass `country_iso2` directly)"
  )

  # Normalize to uppercase for lookup
  iso3_upper <- toupper(iso3)

  # Try to get DHS code using countrycode package
  dhs_code <- countrycode::countrycode(
    sourcevar = iso3_upper,
    origin = "iso3c",
    destination = "dhs",
    warn = FALSE
  )

  # If DHS code not found, try custom mapping for common cases
  if (is.na(dhs_code)) {
    # Custom mapping for codes that might not be in countrycode
    custom_map <- c(
      "BDI" = "BU",  # Burundi
      "COD" = "CD",  # DRC
      "CIV" = "CI",  # Cote d'Ivoire
      "SWZ" = "SZ",  # Eswatini
      "ETH" = "ET",  # Ethiopia
      "GHA" = "GH",  # Ghana
      "GIN" = "GN",  # Guinea
      "KEN" = "KE",  # Kenya
      "LSO" = "LS",  # Lesotho
      "LBR" = "LB",  # Liberia
      "MWI" = "MW",  # Malawi
      "MLI" = "ML",  # Mali
      "MOZ" = "MZ",  # Mozambique
      "NAM" = "NM",  # Namibia
      "NER" = "NI",  # Niger
      "NGA" = "NG",  # Nigeria
      "RWA" = "RW",  # Rwanda
      "SEN" = "SN",  # Senegal
      "SLE" = "SL",  # Sierra Leone
      "ZAF" = "ZA",  # South Africa
      "TZA" = "TZ",  # Tanzania
      "TGO" = "TG",  # Togo
      "UGA" = "UG",  # Uganda
      "ZMB" = "ZM",  # Zambia
      "ZWE" = "ZW",  # Zimbabwe
      "BFA" = "BF",  # Burkina Faso
      "CMR" = "CM",  # Cameroon
      "TCD" = "TD",  # Chad
      "COG" = "CG",  # Congo
      "GAB" = "GA",  # Gabon
      "GMB" = "GM",  # Gambia
      "MRT" = "MR",  # Mauritania
      "AGO" = "AO",  # Angola
      "BEN" = "BJ",  # Benin
      "CAF" = "CF",  # Central African Republic
      "COM" = "KM",  # Comoros
      "GNQ" = "GQ",  # Equatorial Guinea
      "ERI" = "ER",  # Eritrea
      "GNB" = "GW",  # Guinea-Bissau
      "MDG" = "MD",  # Madagascar
      "SOM" = "SO",  # Somalia
      "SSD" = "SS",  # South Sudan
      "SDN" = "SD"   # Sudan
    )

    if (iso3_upper %in% names(custom_map)) {
      dhs_code <- custom_map[[iso3_upper]]
    }
  }

  if (is.na(dhs_code)) {
    cli::cli_abort(
      c(
        "Could not find DHS country code for ISO3: {.val {iso3}}",
        "i" = "Please provide `country_iso2` directly"
      )
    )
  }

  dhs_code
}


#' Round MBG Output Data Frame
#'
#' Applies smart rounding to MBG indicator output:
#' - Integer columns (counts, sample sizes) -> whole numbers
#' - Indicator columns (percentages, rates) -> 2 decimal places
#'
#' @param df Data frame to round.
#'
#' @return Data frame with rounded values.
#'
#' @noRd
.round_mbg_output <- function(df) {

  # Handle list output (adm0/adm1/adm2 format)
  if (is.list(df) && !is.data.frame(df)) {
    return(lapply(df, .round_mbg_output))
  }

  if (is.null(df) || nrow(df) == 0) return(df)


  # Columns that should be integers (counts, sample sizes, IDs)
  integer_patterns <- c(
    "^n_", "samplesize", "sample_size", "n_clusters",
    "n_tested", "n_pos", "survey_numerator", "survey_denominator",
    "n_households", "n_births", "n_deaths",
    "n_fever", "n_sought", "n_women", "n_recent", "n_iptp",
    "n_public", "n_private", "n_none", "n_trained", "n_individuals",
    "n_with_access", "positive", "pop", "cluster_id", "_id$",
    "median_survey_month"
  )

  # Indicator columns (percentages 0-100, or rates like u5mr per 1,000) -> 2 decimal places
  proportion_patterns <- c(
    "^pfpr_", "^itn_", "^irs_", "^anc_", "^csb_", "^anemia",
    "^severe_anemia", "^iptp_", "^epi_", "^u5mr", "^smc_", "^act_", "^eff_cm",
    "^antimal_", "^mal_dx_", "^febrile_rdt_pos", "^malaria_dx", "^fever",
    "^antimalarial",
    "access", "use", "ownership", "coverage", "proportion", "prop_",
    "_low$", "_upp$", "_se$", "^ci_l", "^ci_u",
    "^mean$", "^lower$", "^upper$", "_raw$",
    "tpr", "reprate", "cs_public", "cs_private", "cs_none"
  )

  # Check each column
  for (col in names(df)) {
    if (!is.numeric(df[[col]])) next

    # Check if integer column
    is_integer_col <- any(
      sapply(integer_patterns, function(p) grepl(p, col, ignore.case = TRUE))
    )

    # Check if proportion column
    is_proportion_col <- any(
      sapply(proportion_patterns, function(p) grepl(p, col, ignore.case = TRUE))
    )

    if (is_integer_col) {
      df[[col]] <- round(df[[col]], 0)
    } else if (is_proportion_col) {
      df[[col]] <- round(df[[col]], 2)
    } else {
      # Default: 2 decimal places for other numerics
      df[[col]] <- round(df[[col]], 2)
    }
  }

  df
}


#' Get Relative Path from Project Root
#'
#' Extracts the relative path portion from an absolute path by removing
#' the project root prefix. Uses working directory as reference.
#'
#' @param path Character. The absolute path.
#'
#' @return Character. The relative path from project root.
#'
#' @noRd
.relative_path <- function(path) {
  path <- as.character(path)

  # Try to extract a short project-relative path first
  # Matches SNT project patterns like: 03_outputs/3.4_model/tables/file.tif
  match <- regmatches(
    path,
    regexpr("(01_data|02_scripts|03_outputs|04_reports|05_metadata_docs)/.*$", path)
  )
  if (length(match) > 0 && nchar(match) > 0) {
    return(match)
  }

  # Fall back to fs::path_rel, but only if it doesn't produce a long ../ chain
  rel <- tryCatch(as.character(fs::path_rel(path, start = getwd())), error = function(e) NULL)
  if (!is.null(rel) && !grepl("^\\.\\./\\.\\./\\.\\./", rel)) {
    return(rel)
  }

  # Final fallback: just the filename
  basename(path)
}


#' @rdname mbg_pipeline
#' @usage # Deprecated: use run_mbg_pipeline() instead
#' @export
run_mbg_indicator_pipeline <- run_mbg_pipeline


#' Summarise the data behind one survey's MBG inputs
#'
#' @description
#' Every `calc_*_mbg()` function returns cluster tables with the same
#' schema - `cluster_id`, `indicator` (numerator), `samplesize`
#' (denominator), `x`, `y` - so a single summary works across indicators.
#'
#' The column that matters most is `clusters_with_event`: a binomial SPDE
#' model fitted to clusters that are almost all `0 / n` produces a surface
#' driven by the prior and the population weights rather than by the data.
#' The fit succeeds, the map looks smooth, and nothing in the output says
#' the signal came from 24 clusters. This table says it.
#'
#' @param cluster_data Named list of cluster data.tables for one survey.
#' @param survey_type Survey type label.
#' @param survey_year Survey year.
#' @param recodes_loaded Named integer vector of rows per recode read.
#' @return A tibble, one row per indicator.
#' @keywords internal
#' @noRd
.mbg_survey_audit <- function(
  cluster_data,
  survey_type,
  survey_year,
  recodes_loaded = NULL
) {
  if (length(cluster_data) == 0) {
    return(tibble::tibble())
  }

  recode_str <- if (is.null(recodes_loaded) || length(recodes_loaded) == 0) {
    NA_character_
  } else {
    paste(
      names(recodes_loaded), format(recodes_loaded, big.mark = ","),
      sep = ":", collapse = ", "
    )
  }

  rows <- lapply(names(cluster_data), function(ind_name) {
    dt <- cluster_data[[ind_name]]

    if (is.null(dt) || nrow(dt) == 0 ||
          !all(c("indicator", "samplesize") %in% names(dt))) {
      return(NULL)
    }

    n_event <- sum(dt$indicator, na.rm = TRUE)
    n_denom <- sum(dt$samplesize, na.rm = TRUE)

    tibble::tibble(
      survey_type = survey_type,
      survey_year = as.integer(survey_year),
      indicator = ind_name,
      n_clusters = nrow(dt),
      n_denominator = as.numeric(n_denom),
      n_numerator = as.numeric(n_event),
      pct = if (n_denom > 0) 100 * n_event / n_denom else NA_real_,
      clusters_with_event = sum(dt$indicator > 0, na.rm = TRUE),
      pct_clusters_with_event = 100 *
        sum(dt$indicator > 0, na.rm = TRUE) / nrow(dt),
      recodes_loaded = recode_str
    )
  })

  purrr::list_rbind(rows[!vapply(rows, is.null, logical(1))])
}


#' Warn when an indicator's clusters are too sparse to model
#'
#' @param audit Audit tibble from `.mbg_survey_audit()`.
#' @param min_clusters_with_event Threshold below which a warning is
#'   emitted. Not a hard stop: sparsity is a judgement for the analyst,
#'   and a low-transmission surface can still be the right output.
#' @keywords internal
#' @noRd
.mbg_flag_sparse <- function(audit, min_clusters_with_event = 20L) {
  if (nrow(audit) == 0) {
    return(invisible(audit))
  }

  sparse <- audit[audit$clusters_with_event < min_clusters_with_event, ]

  if (nrow(sparse) > 0) {
    cli::cli_alert_warning(
      "Sparse data for {nrow(sparse)} indicator(s) - the fitted surface \\
       will be driven largely by the prior:"
    )
    cli::cli_ul(paste0(
      sparse$indicator, ": ", sparse$clusters_with_event, "/",
      sparse$n_clusters, " clusters with an event, ",
      round(sparse$pct, 2), "% overall"
    ))
  }

  invisible(audit)
}
