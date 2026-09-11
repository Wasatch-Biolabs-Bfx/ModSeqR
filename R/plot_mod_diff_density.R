#' Plot Case vs Control Methylation Fractions as a Density Heatmap
#'
#' Generates a 2-D density heatmap of `mh_frac_case` vs `mh_frac_control` methylation
#' fractions from a differential-methylation table in a DuckDB database.
#' Density is a SQL-aggregated 2-D histogram rendered as a raster layer.
#' Optional threshold lines can be drawn above and below the identity line.
#'
#' @param mod_db A path to the modification DuckDB database, or an open database connection object.
#' @param table_name A string specifying the table name within the database. Required columns:
#'   \code{mh_frac_case} and \code{mh_frac_control}.
#' @param thresh A numeric vector of length 1 or 2 giving offset distances from the
#'   identity line at which to draw dashed red threshold lines (default \code{c(0.2, 0.3)}).
#'   For each value \code{t}, lines are drawn at \code{y = x + t} and \code{y = x - t}.
#'   If \code{NULL}, no threshold lines are drawn.
#' @param palette A string specifying the viridis color palette for density shading
#'   (default \code{"turbo"}). Other options include \code{"viridis"}, \code{"plasma"},
#'   \code{"cividis"}, etc.
#' @param n_kde Integer. Histogram grid resolution (legacy name), default 250,
#'   maximum 500. At most n_kde squared cells are transferred to R.
#' @param table Deprecated. Use \code{table_name} instead.
#'
#' @return Invisibly returns the \code{"mod_db"} object (connection closed on return). The plot
#'   is printed to the current graphics device. \code{last_result} is set to the \code{ggplot}
#'   object.
#'
#' @details
#' The function bins paired fractions in SQL on the unit square \code{[0,1]²},
#' normalizes bin counts to density,
#' and renders the surface using \code{geom_raster}. A solid black identity line
#' (\code{y = x}) is overlaid for reference. If \code{thresh} is non-\code{NULL},
#' dashed red lines are added at \code{y = x ± t} for each value \code{t} in
#' \code{thresh}. Both axes are constrained to \code{[0, 1]}.
#'
#' @examples
#' \dontrun{
#' plot_mod_diff_density("my_data/my.mod.db", table_name = "chr5", thresh = c(0.25, 0.35))
#' }
#'
#' @importFrom DBI dbExistsTable
#' @importFrom dplyr tbl select filter collect
#' @importFrom ggplot2 ggplot aes geom_abline geom_raster coord_equal labs theme_minimal
#' @importFrom ggplot2 scale_fill_viridis_c
#' @importFrom MASS kde2d
#' @export

plot_mod_diff_density <- function(mod_db,
                                  table_name,
                                  thresh   = c(0.2, 0.3),
                                  palette  = "turbo",
                                  n_kde    = 250,
                                  table    = NULL)
{
  if (!is.null(table)) {
    warning("'table' is deprecated; use 'table_name' instead.", call. = FALSE)
    table_name <- table
  }

  mod_db <- .modhelper_connectDB(mod_db)

  if (!DBI::dbExistsTable(.get_con(mod_db), table_name))
    stop(table_name, " table does not exist.")

  # Check required columns
  .modhelper_check_cols(.get_con(mod_db), table_name, c("mh_frac_case", "mh_frac_control"))

  n_kde <- .window_integer(n_kde,"n_kde",500)
  con <- .get_con(mod_db)
  bins <- DBI::dbGetQuery(con,sprintf("SELECT
    LEAST(%s-1,FLOOR(mh_frac_case*%s))::INTEGER i,
    LEAST(%s-1,FLOOR(mh_frac_control*%s))::INTEGER j,COUNT(*) n
    FROM %s WHERE mh_frac_case BETWEEN 0 AND 1 AND mh_frac_control BETWEEN 0 AND 1
    GROUP BY i,j",n_kde,n_kde,n_kde,n_kde,.mod_qi(con,table_name)))
  if(!nrow(bins)) stop("No finite fractions in [0,1] to plot.")
  surf <- expand.grid(i=0:(n_kde-1),j=0:(n_kde-1))
  surf$x <- (surf$i+.5)/n_kde; surf$y <- (surf$j+.5)/n_kde; surf$z <- 0
  surf$z[bins$i+bins$j*n_kde+1] <- bins$n/sum(bins$n)*n_kde^2

  # ── base plot  -----------------------------------------------------------
  p <- ggplot2::ggplot(surf, ggplot2::aes(x, y, fill = z)) +
    ggplot2::geom_raster(interpolate = TRUE) +
    ggplot2::scale_fill_viridis_c(
      option = palette, name = "Binned density", guide = "colourbar"
    ) +
    ggplot2::geom_abline(slope = 1, intercept = 0, colour = "black")

  if (!is.null(thresh)) {
    for (t in thresh) {
      p <- p +
        ggplot2::geom_abline(slope = 1, intercept =  t, colour = "red", linetype = "dashed") +
        ggplot2::geom_abline(slope = 1, intercept = -t, colour = "red", linetype = "dashed")
    }
  }

  p <- p +
    ggplot2::coord_equal(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE) +
    ggplot2::labs(
      title = "Case vs Control Mod Fractions",
      x = "mh_frac_case",
      y = "mh_frac_control"
    ) +
    ggplot2::theme_minimal()

  print(p)
  mod_db$last_result <- p
  invisible(mod_db)
}
