# Exact global BH on a narrow distinct-p-value table; ties use their maximum rank.
.mod_adjust_bh <- function(con, table, pvalue = "p_val", adjusted = "p_adjust") {
  qi <- function(x) .mod_qi(con, x)
  stage <- qi(basename(tempfile("_modseqr_bh_")))
  on.exit(try(DBI::dbExecute(con, paste("DROP TABLE IF EXISTS", stage)), silent = TRUE), add = TRUE)
  DBI::dbExecute(con, sprintf(
    "CREATE TABLE %s AS WITH counts AS (
    SELECT %s AS p,COUNT(*) n FROM %s WHERE %s IS NOT NULL GROUP BY %s),
    ranks AS (SELECT p,SUM(n) OVER(ORDER BY p ROWS UNBOUNDED PRECEDING) r,SUM(n) OVER() total FROM counts)
    SELECT p,LEAST(1.0,MIN(p*total/r) OVER(ORDER BY p DESC ROWS UNBOUNDED PRECEDING)) AS adjusted FROM ranks",
    stage, qi(pvalue), qi(table), qi(pvalue), qi(pvalue)
  ))
  fields <- DBI::dbListFields(con, table)
  select <- paste(paste0("s.", qi(setdiff(fields, c(pvalue, adjusted)))), collapse = ",")
  if (nzchar(select)) select <- paste0(select, ",")
  DBI::dbExecute(con, sprintf(
    "CREATE OR REPLACE TABLE %s AS SELECT %s
    CASE WHEN s.%s IS NULL THEN NULL ELSE GREATEST(s.%s,%.17g) END AS %s,
    CASE WHEN s.%s IS NULL THEN NULL ELSE GREATEST(b.adjusted,%.17g) END AS %s
    FROM %s s LEFT JOIN %s b ON s.%s=b.p", qi(table), select, qi(pvalue), qi(pvalue), .Machine$double.xmin,
    qi(pvalue), qi(pvalue), .Machine$double.xmin, qi(adjusted), qi(table), stage, qi(pvalue)
  ))
}
