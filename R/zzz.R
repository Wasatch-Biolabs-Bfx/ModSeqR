#' @useDynLib ModSeqR, .registration = TRUE
#' @importFrom Rcpp evalCpp
NULL

#' ModSeqR: Methylation Data Analysis from Nanopore Sequencing
#'
#' ModSeqR is an R package developed by Wasatch Biolabs for efficient
#' preprocessing, summarization, and visualization of methylation data.
#' It supports native DNA methylation sequencing workflows and is
#' optimized for high-throughput pipelines.
#'
#' @section Features:
#' - Database-backed storage using DuckDB
#' - Sliding window, positional, regional, and read-level summarization of methylation levels
#' - Support for multiple methylation contexts
#' - Quality Control Visualization
#' - Efficient Differential Methylation Analysis
#'
#' @section The mod_db object:
#' Most ModSeqR functions accept and return an object of class \code{"mod_db"}, a named
#' list with five slots:
#' \describe{
#'   \item{\code{db_file}}{Character. Path to the \code{.mod.db} DuckDB file on disk.}
#'   \item{\code{current_table}}{Character or \code{NULL}. Name of the most recently
#'     written or active table; updated automatically by pipeline functions.}
#'   \item{\code{last_result}}{The most recently computed in-memory result (e.g., a
#'     correlation matrix, a PCA list). \code{NULL} if no result has been stored yet.
#'     Retrieve with \code{get_mod_result(mod_db)} or \code{mod_db$last_result}.}
#'   \item{\code{config}}{Named list of DuckDB resource settings supplied at connection
#'     time: \code{memory_limit}, \code{temp_dir}, \code{threads}. \code{NULL} values
#'     fall back to auto-detected defaults (~50\% of RAM, a scratch directory
#'     beside the database, up to four logical cores).}
#'   \item{\code{.conn_env}}{Environment (reference semantics) that holds the live DBI
#'     connection (\code{con}) and the normalised file path (\code{db_key}) used by the
#'     duplicate-connection registry. Do not access this slot directly — use
#'     \code{\link{connect_mod_db}()}, \code{\link{disconnect_mod_db}()}, or let the
#'     connection open lazily when the first pipeline function runs.}
#' }
#'
#' Printing a \code{mod_db} object (e.g., \code{print(mod_db)} or just typing the
#' variable name) shows the key slots:
#'
#' \preformatted{
#' <mod_db object>
#' Database file:
#'   my_data.mod.db
#' Current table:
#'   mod_diff_windows
#' Connection:
#'   persistent (open)
#' Last result: <matrix> [6 x 6]
#' }
#'
#' Because most functions return \code{invisible(mod_db)}, they can be chained with
#' the native pipe:
#'
#' \preformatted{
#' mod_db <- make_mod_db(ch3_files, "my_db") |>
#'   summarize_mod_windows()              |>
#'   calc_mod_diff(cases = ..., controls = ...)
#' }
#'
#' \strong{Connection lifecycle}
#'
#' \code{make_mod_db()} closes its build connection and returns a \emph{disconnected}
#' object. The first pipeline call auto-opens a connection lazily. To connect to a
#' database that already exists on disk, use \code{connect_mod_db()}. To close
#' explicitly, use \code{disconnect_mod_db()}. The connection closes automatically
#' when the \code{mod_db} object is garbage-collected.
#'
#' \preformatted{
#' # New database — auto-connects on first pipeline call
#' mod_db <- make_mod_db(ch3_files, "my_db") |>
#'   summarize_mod_windows()              |>
#'   calc_mod_diff(cases = ..., controls = ...)
#'
#' # Existing database — connect explicitly
#' mod_db <- connect_mod_db("my_db.mod.db")
#' mod_db <- summarize_mod_windows(mod_db)
#' disconnect_mod_db(mod_db)   # or let GC handle it
#' }
#'
#' Functions that compute an in-memory result (\code{calc_mod_samplecor},
#' \code{plot_mod_pca}, \code{calc_mod_diff}) store it in \code{last_result} so it
#' can be retrieved after the pipe without breaking the chain:
#'
#' \preformatted{
#' mod_db    <- calc_mod_samplecor(mod_db)
#' cor_mat   <- get_mod_result(mod_db)   # numeric correlation matrix
#'
#' mod_db    <- plot_mod_pca(mod_db)
#' pca_list  <- get_mod_result(mod_db)   # list(pca = <prcomp>, scores = <data frame>)
#' }
#'
#' @author
#' Jonathon Hill \email{jonathon@wasatchbiolabs.com} (aut, cre)
#' Hailey Zimmerman \email{hailey@renewbt.com} (aut)
#' 
#' @name ModSeqR
#'
#' @references
#' Wasatch Biolabs (2025). *ModSeqR: Tools for Methylation Analysis in Clinical and Research Settings.*
#' https://www.wasatchbiolabs.com/
#' 
#' For bug reports and feature requests:  
#' https://github.com/Wasatch-Biolabs-Bfx/ModSeqR
"_PACKAGE"

# Package-level registry — maps normalised db_path → .conn_env for duplicate detection.
.active_connections <- new.env(parent = emptyenv())

.onAttach <- function(lib, pkg)
{
  pv <- utils::packageVersion(pkg)
  msg1 <- 
    glue::glue("========================================",  
               "    ╔╦╗╔═╗╔╦╗╔═╗╔═╗╔═╗ ╦═╗                ",
               "    ║║║║ ║ ║║╚═╗║╣ ║═╬╗╠╦╝               ",
               "    ╩ ╩╚═╝═╩╝╚═╝╚═╝╚═╝╚╩╚═{pv}              ",
               "========================================",
               .sep = "\n")
  
  msg2 <- paste("ModSeqR v", utils::packageVersion(pkg))
  
  if (interactive()) {
    packageStartupMessage(msg1)
  } else {
    packageStartupMessage(msg2)
  }
  
  packageStartupMessage("Created by Wasatch Biolabs")
  packageStartupMessage("Research & Clinical Nanopore Sequencing")
  packageStartupMessage("www.wasatchbiolabs.com")
  packageStartupMessage("")
  packageStartupMessage("This package is licensed for personal") 
  packageStartupMessage("and internal research use only.")
  packageStartupMessage("See the LICENSE file or visit")
  packageStartupMessage("https://github.com/Wasatch-Biolabs-Bfx/ModSeqR/blob/main/LICENSE.")
}
