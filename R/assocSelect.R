#' Select Variable Subsets with Low Association (Mixed-Type Data Frame Interface)
#'
#' Identifies combinations of variables of any common data type (numeric,
#' ordered factors, or unordered) factors—whose *pair-wise association* does not
#' exceed a user-supplied threshold.
#' The routine wraps \code{\link{MatSelect}()} and handles all pre-processing
#' (type conversion, missing-row removal, constant-column removal) for typical
#' data-frame/tibble/data-table inputs.
#'
#' A single call can therefore screen a data set that mixes continuous and
#' categorical features and return every subset whose internal associations are
#' “sufficiently low” under the metric(s) you choose.
#'
#' Rows containing \code{NA} are dropped with a warning; constant columns
#' (a single distinct value) are excluded with a warning.
#'
#' @param df A data frame (or tibble / data.table). May contain any mix of:
#'   \itemize{
#'     \item numeric / integer (treated as numeric)
#'     \item ordered factors
#'     \item unordered factors (character vectors are coerced to factors)
#'   }
#' @param threshold Numeric in \eqn{(0,1]}. Maximum allowed pair-wise
#'   \emph{absolute} association. Default \code{0.7}.
#' @param method Character; the subset-search algorithm. One of
#'   \code{"els"} or \code{"bron-kerbosch"}.  If \code{NULL} (default) the
#'   function selects automatically: ELS when \code{force_in} is supplied,
#'   otherwise Bron–Kerbosch.
#' @param force_in Optional character vector or column indices specifying
#'   variables that must appear in every returned subset.
#' @param method_num_num Association measure for numeric–numeric pairs.
#'   One of \code{"pearson"} (default), \code{"spearman"}, \code{"kendall"},
#'   \code{"bicor"}, \code{"distance"}, or \code{"maximal"}.
#' @param method_num_ord Association measure for numeric–ordered pairs.
#'   One of \code{"spearman"} (default) or \code{"kendall"}.
#' @param method_ord_ord Association measure for ordered–ordered pairs.
#'   One of \code{"spearman"} (default) or \code{"kendall"}.
#' @param ...  Additional arguments passed unchanged to \code{\link{MatSelect}()}
#'   (e.g., \code{use_pivot = TRUE} for Bron–Kerbosch).
#'
#' @return A \code{\link{CorrCombo}} object containing:
#'   \itemize{
#'     \item all valid subsets,
#'     \item their summary association statistics,
#'     \item metadata (algorithm used, rows kept, forced-in variables, etc.).
#'   }
#'   The object’s \code{show()} method prints the association metrics that were
#'   \emph{actually used} for this data set.
#'
#'   Two additional attributes are attached to the returned object:
#'   \describe{
#'     \item{assoc_methods_used}{Named list mapping each variable-type-pair
#'       combination that actually occurs in \code{df} (e.g.
#'       \code{"numeric_numeric"}, \code{"numeric_factor"}) to the association
#'       method used for it.}
#'     \item{assoc_methods_all}{Named list mapping every possible
#'       variable-type-pair combination to its resolved method, regardless of
#'       whether that combination occurs in \code{df}.}
#'   }
#'
#' @details
#' The default association measure for each variable-type combination is:
#'
#' \describe{
#'   \item{numeric – numeric}{\code{method_num_num} (default \code{"pearson"})}
#'   \item{numeric – ordered}{\code{method_num_ord}}
#'   \item{numeric – unordered}{\code{"eta"} (the correlation ratio
#'     \eqn{\eta = \sqrt{\eta^{2}}} of a one-way ANOVA)}
#'   \item{ordered – ordered}{\code{method_ord_ord}}
#'   \item{ordered – unordered}{\code{"cramersv"}}
#'   \item{unordered – unordered}{\code{"cramersv"}}
#' }
#'
#' Every measure above is a correlation magnitude in \eqn{[0,1]}, so
#' \code{threshold} means the same thing for every variable-type pair. \eqn{\eta}
#' is the multiple correlation between the numeric variable and the factor and
#' equals the absolute point-biserial correlation for a two-level factor;
#' Cramer's V equals the absolute phi coefficient for a 2x2 table. A binary
#' variable therefore gets the same association whether it is supplied as a
#' 0/1 numeric column or as a two-level factor.
#' External packages are required for
#' \code{"bicor"} (\pkg{WGCNA}),
#' \code{"distance"} (\pkg{energy}),
#' and \code{"maximal"} (\pkg{minerva}); an informative error is thrown if they
#' are missing.
#'
#'@seealso [corrSelect()], [MatSelect()], [corrSubset()]
#'
#' @examples
#' set.seed(42)
#' df <- data.frame(
#'   height = rnorm(15, 170, 10),
#'   weight = rnorm(15, 70, 12),
#'   group  = factor(rep(LETTERS[1:3], each = 5)),
#'   score  = ordered(sample(c("low","med","high"), 15, TRUE))
#' )
#'
#' ## keep every subset whose internal associations <= 0.6
#' assocSelect(df, threshold = 0.6)
#'
#' ## use Kendall for all rank-based comparisons and force 'height' to appear
#' assocSelect(df,
#'             threshold       = 0.5,
#'             method_num_num  = "kendall",
#'             method_num_ord  = "kendall",
#'             method_ord_ord  = "kendall",
#'             force_in        = "height")
#'
#' @importFrom stats complete.cases
#' @export
assocSelect <- function(df,
                        threshold = 0.7,
                        method = NULL,
                        force_in = NULL,
                        method_num_num = c("pearson", "spearman", "kendall",
                                           "bicor", "distance", "maximal"),
                        method_num_ord = c("spearman", "kendall"),
                        method_ord_ord = c("spearman", "kendall"),
                        ...) {

  ## ---------- preprocessing ----------
  df <- as.data.frame(df)
  # Auto-convert and drop unused levels
  df <- .auto_convert_types(df)

  if (ncol(df) < 2) stop("`df` needs at least two columns.")

  # Validate threshold
  .validate_threshold(threshold)

  # Resolve `force_in` (numeric indices or names) against the original,
  # type-coerced data frame's columns, before any row/column filtering below
  # removes candidates from consideration. Shared with corrSelect() so both
  # data-frame entry points validate and report on `force_in` identically.
  force_in <- .resolve_force_in(force_in, names(df))

  valid_types <- c("numeric", "ordered", "factor")
  types <- vapply(df, function(x) class(x)[1], character(1))
  bad   <- names(df)[!types %in% valid_types]
  if (length(bad))
    stop("Unsupported column types in: ", paste(bad, collapse = ", "))

  dropped <- sum(!complete.cases(df))
  if (dropped) {
    df <- df[complete.cases(df), , drop = FALSE]
    warning(sprintf("Removed %d row%s with missing values.",
                    dropped, if (dropped == 1) "" else "s"))
  }

  if (nrow(df) < 2) {
    stop("Fewer than two complete-case rows remain after removing missing values: ",
         "cannot compute associations.")
  }

  # Drop constant variables
  df <- .drop_constant_columns(df)
  if (ncol(df) < 2) stop("Less than two columns remain after excluding constants.")
  types <- types[names(df)]

  ## ---------- finalise methods ----------
  method_num_num <- match.arg(method_num_num)
  method_num_ord <- match.arg(method_num_ord)
  method_ord_ord <- match.arg(method_ord_ord)

  full_assoc_methods <- .full_assoc_method_map(method_num_num, method_num_ord, method_ord_ord)

  ## ---------- build matrix ----------
  built <- .mixed_type_assoc_matrix(df, types, full_assoc_methods)
  mat <- built$mat
  assoc_methods_used <- built$assoc_methods_used

  ## ---------- force_in (already name/index-validated above) against the
  ## final, filtered matrix, then convert to indices ----------
  if (!is.null(force_in)) {
    if (!all(force_in %in% colnames(mat))) {
      missing <- setdiff(force_in, colnames(mat))
      stop("The following `force_in` columns were excluded from the association analysis: ",
           paste(missing, collapse = ", "))
    }
    force_in <- match(force_in, colnames(mat))
  }

  ## ---------- subset selection ----------
  if (anyNA(mat)) {
    stop("Association matrix contains NA values. This may be caused by sparse combinations or unused factor levels.")
  }
  res <- MatSelect(mat, threshold, method, force_in, ...)
  res@n_rows_used <- nrow(df)
  res@cor_method  <- "mixed"

  # Save methods used as attributes (not properties)
  attr(res, "assoc_methods_used") <- assoc_methods_used
  attr(res, "assoc_methods_all")  <- full_assoc_methods

  res
}
