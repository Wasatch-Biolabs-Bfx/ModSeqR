#' Discover CpG-consistent regions and optionally test independent samples
#' @param mod_db A mod_db object.
#' @param discovery_cases,discovery_controls Explicit biological samples used only for discovery.
#' @param test_cases,test_controls Optional independent samples for final inference.
#'   Both groups must be supplied together and disjoint from discovery samples.
#' @param input_table Raw calls or unique position counts.
#' @param output_table Named region-boundary output. Intermediate names use this prefix.
#' @param window_size,step_size Coarse discovery window width and step in bases.
#' @param min_diff Minimum absolute coarse mean-fraction difference.
#' @param boundary_diff Minimum absolute individual-CpG mean-fraction difference.
#' @param min_samples Covered samples required per group at each discovery unit.
#' @param min_sites Minimum CpGs in a final consistent stretch.
#' @param max_gap Maximum bases between consecutive informative CpGs in one stretch.
#' @param mod_type Modification count label, default mh.
#' @param mod_code Modification codes used when summarizing raw calls.
#' @param calc_type Final independent region-test method, default beta_bin.
#' @param resume Resume matching interrupted work.
#' @details Coarse effect screening selects candidate spans. Per-CpG discovery
#' effects refine edges and split opposite or insufficient effects inside a span.
#' Final boundaries enclose observed CpG anchors; bases between observed anchors
#' remain unresolved. Density is not used. No discovery p-value is reported as
#' region significance. Final tests re-summarize unique inside-region positions
#' from explicitly independent samples and correct across final regions.
#' Sample-name disjointness cannot establish biological independence: do not split
#' technical replicates or repeated measurements of the same subject across sets.
#' @return Invisibly mod_db; last_result names boundaries, evidence, summaries and tests.
#' @export
discover_mod_regions <- function(
  mod_db, discovery_cases, discovery_controls,
  test_cases = NULL, test_controls = NULL, input_table = "calls", output_table = "adaptive_regions",
  window_size = 1000, step_size = 250, min_diff = .2, boundary_diff = .1, min_samples = 2,
  min_sites = 3, max_gap = 1000, mod_type = "mh", mod_code = c("m", "h", "m + h"),
  calc_type = "beta_bin", resume = TRUE
) {
  mod_db <- .modhelper_connectDB(mod_db)
  con <- .get_con(mod_db)
  qi <- function(x) .mod_qi(con, x)
  qs <- function(x) .mod_qs(con, x)
  discovery <- c(discovery_cases, discovery_controls)
  testing <- c(test_cases, test_controls)
  if (!length(discovery_cases) || !length(discovery_controls) || anyNA(discovery) || anyDuplicated(discovery)) stop("Discovery groups must be nonempty and disjoint.")
  if (xor(is.null(test_cases), is.null(test_controls)) || anyDuplicated(testing) || anyNA(testing) || any(testing %in% discovery)) stop("Final test groups must be nonempty, disjoint, and independent of discovery samples.")
  if (!is.null(test_cases) && (!length(test_cases) || !length(test_controls))) stop("Both test groups need samples.")
  for (v in c("min_diff", "boundary_diff")) if (length(get(v)) != 1 || !is.finite(get(v)) || get(v) <= 0 || get(v) > 1) stop(v, " must lie in (0,1].")
  min_sites <- .window_integer(min_sites, "min_sites")
  min_samples <- .window_integer(min_samples, "min_samples")
  max_gap <- .window_integer(max_gap, "max_gap")
  if (step_size > window_size) stop("Discovery steps must not leave gaps between windows.")
  source <- input_table
  if ("call_code" %in% DBI::dbListFields(con, input_table)) source <- .mod_cached_positions(mod_db, input_table, mod_code, "-", "c")$current_table
  .modhelper_check_cols(con, source, c("sample_name", "chrom", "start", "end", "num_calls", paste0(mod_type, "_counts")))
  if (any(c("num_sites", "region_name") %in% DBI::dbListFields(con, source))) stop("Discovery needs unique positions, not window or region summaries.")
  names <- paste0(output_table, c("_coarse", "_candidates", "_evidence", "_summaries", "_tests"))
  summarize_mod_windows(mod_db, input_table = source, output_table = names[1], window_size = window_size, step_size = step_size, samples = discovery, mod_code = mod_code, resume = resume, progress = FALSE)
  case <- paste(qs(discovery_cases), collapse = ",")
  control <- paste(qs(discovery_controls), collapse = ",")
  effect <- function(from) paste0('SELECT chrom,start,"end",AVG(', qi(paste0(mod_type, "_counts")), "*1.0/num_calls) FILTER(WHERE sample_name IN (", case, "))-AVG(", qi(paste0(mod_type, "_counts")), "*1.0/num_calls) FILTER(WHERE sample_name IN (", control, ")) effect,COUNT(DISTINCT sample_name) FILTER(WHERE sample_name IN (", case, ")) n_case,COUNT(DISTINCT sample_name) FILTER(WHERE sample_name IN (", control, ")) n_control FROM ", from, " WHERE num_calls>0 AND sample_name IN (", paste(qs(discovery), collapse = ","), ') GROUP BY chrom,start,"end"')
  .mod_query(mod_db, names[1], names[2], paste0("SELECT * FROM (", effect(qi(names[1])), ") s WHERE ABS(effect)>=", min_diff, " AND n_case>=", min_samples, " AND n_control>=", min_samples), kind = "region-candidates", resume = resume)
  fine <- paste0("SELECT p.*,CASE WHEN n_case>=", min_samples, " AND n_control>=", min_samples, " AND ABS(effect)>=", boundary_diff, " THEN SIGN(effect) ELSE 0 END direction FROM (", effect(qi(source)), ") p WHERE EXISTS(SELECT 1 FROM ", qi(names[2]), ' c WHERE c.chrom=p.chrom AND p.start>=c.start AND p.start<c."end")')
  .mod_query(mod_db, source, names[3], fine, kind = "region-evidence", dependencies = c(source, names[2]), resume = resume)
  query <- paste0("WITH lagged AS (SELECT *,LAG(start) OVER w previous_start,LAG(direction) OVER w previous_direction FROM ", qi(names[3]), " WINDOW w AS (PARTITION BY chrom ORDER BY start)),numbered AS (SELECT *,SUM(CASE WHEN previous_direction IS NULL OR previous_direction<>direction OR start-previous_start>", max_gap, ' THEN 1 ELSE 0 END) OVER(PARTITION BY chrom ORDER BY start ROWS UNBOUNDED PRECEDING) region_id FROM lagged),regions AS (SELECT chrom,MIN(start) AS start,MAX("end") AS "end",direction,COUNT(*) num_sites,AVG(effect) discovery_effect FROM numbered WHERE direction<>0 GROUP BY chrom,region_id,direction HAVING COUNT(*)>=', min_sites, ') SELECT *,chrom||\'_\'||start||\'_\'||"end" region_name,\'observed_cpg_extent\' boundary_status FROM regions')
  .mod_query(mod_db, names[3], output_table, query, kind = "adaptive-regions", resume = resume, parameters = list(discovery_cases = discovery_cases, discovery_controls = discovery_controls, independent_samples = testing))
  count <- DBI::dbGetQuery(con, paste("SELECT COUNT(*) n FROM", qi(output_table)))$n
  if (length(testing) && count) {
    summarize_mod_regions(mod_db, input_table = source, output_table = names[4], region_file = output_table, samples = testing, mod_code = mod_code, resume = resume)
    calc_mod_diff(mod_db, input_table = names[4], output_table = names[5], cases = test_cases, controls = test_controls, mod_type = mod_type, calc_type = calc_type, min_samples = min_samples, resume = resume)
  }
  mod_db$current_table <- output_table
  mod_db$last_result <- list(boundaries = output_table, evidence = names[3], summaries = if (length(testing) && count) names[4] else NULL, tests = if (length(testing) && count) names[5] else NULL, discovery_samples = discovery, test_samples = testing)
  invisible(mod_db)
}
