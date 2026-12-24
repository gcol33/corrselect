#' Model-Based Predictor Pruning
#'
#' `modelPrune()` performs iterative removal of fixed-effect predictors based on
#' model diagnostics (e.g., VIF) until all remaining predictors satisfy a
#' specified threshold. It supports linear models, generalized linear models,
#' and mixed models.
#'
#' @param formula A model formula specifying the response and predictors.
#'   May include random effects for mixed models (e.g., `y ~ x1 + x2 + (1|group)`).
#' @param data A data.frame containing the variables in the formula.
#' @param engine Either a character string for built-in engines, or a list defining a custom engine.
#'
#'   **Built-in engines** (character string):
#'   - `"lm"` (default): Linear models via `stats::lm()`
#'   - `"glm"`: Generalized linear models via `stats::glm()` (requires `family` argument)
#'   - `"lme4"`: Mixed models via `lme4::lmer()` or `lme4::glmer()` (requires lme4 package)
#'   - `"glmmTMB"`: Generalized linear mixed models via `glmmTMB::glmmTMB()` (requires glmmTMB package)
#'
#'   **Custom engine** (named list with required components):
#'   - `fit`: function(formula, data, ...) that returns a fitted model object.
#'     `formula` is the caller's formula with the pruned terms left out:
#'     `offset()` terms, random-effect terms and a removed intercept (written
#'     as a leading `0 +`) are passed on in every fit
#'   - `diagnostics`: function(model, fixed_effects) that returns a named numeric vector
#'     of diagnostic scores (one per fixed effect, higher values = worse)
#'   - `name` (optional): character string used in error messages (default: "custom")
#' @param criterion Character string specifying the diagnostic criterion for pruning.
#'   For built-in engines, supported values are:
#'   - `"vif"` (default): Variance Inflation Factor. Measures how much the variance
#'     of a coefficient is inflated due to collinearity. Values > 5-10 indicate
#'     problematic multicollinearity.
#'   - `"condition_number"`: Condition index of the principal directions that
#'     carry a predictor's coefficient variance, from a singular value
#'     decomposition of the design matrix (see Details). Runs from 1 up to the
#'     overall condition number; higher values indicate greater collinearity.
#'   For custom engines, this parameter is ignored (diagnostics are computed by the
#'   engine's `diagnostics` function).
#' @param limit Numeric scalar. Maximum allowed value for the criterion.
#'   Predictors with diagnostic values exceeding this limit are iteratively removed.
#'   Default: 5 (common VIF threshold).
#' @param force_in Character vector of predictor names that must be retained
#'   in the final model. These variables will not be removed during pruning.
#'   Default: NULL.
#' @param max_steps Integer. Maximum number of pruning iterations. If NULL (default),
#'   pruning continues until all diagnostics are below the limit or no more
#'   removable predictors remain.
#' @param marginality Logical. If `TRUE` (default), pruning respects the
#'   marginality principle: a term is never removed while a higher-order term
#'   containing it (e.g. `x1:x2` for `x1`) is still in the model. See Details.
#' @param ... Additional arguments passed to the modeling function (e.g., `family`
#'   for glm/glmer, control parameters for lme4/glmmTMB). The model-frame
#'   arguments `weights`, `subset`, `offset`, `etastart` and `mustart` may
#'   refer to columns of `data` by name (`weights = w`, `subset = x > 0`), as
#'   in `lm()`, or be given as vectors (`weights = data$w`). Columns of `data`
#'   take precedence over objects of the same name in the calling environment.
#'
#' @return A data.frame containing only the retained fixed-effect predictors
#'   (and response), plus any random-effect grouping/slope variables for
#'   mixed-model engines. The result has the following attributes:
#'   \describe{
#'     \item{selected_vars}{Character vector of retained predictor names}
#'     \item{removed_vars}{Character vector of removed predictor names (in order of removal)}
#'     \item{engine}{Character string indicating which engine was used (for custom engines, this is the engine's `name` field)}
#'     \item{criterion}{Character string indicating which criterion was used}
#'     \item{limit}{The threshold value used}
#'     \item{final_model}{The final fitted model object. For built-in engines
#'       its call is written in terms of the caller's own `data` and `...`
#'       arguments, so `update()`, `drop1()` and `step()` work on it as on a
#'       model fitted directly}
#'   }
#'
#' @details
#' `modelPrune()` works by:
#' 1. Parsing the formula to identify fixed-effect predictors
#' 2. Fitting the initial model
#' 3. Computing diagnostics for each fixed-effect predictor
#' 4. Checking feasibility of `force_in` constraints
#' 5. Iteratively removing the predictor with the worst diagnostic value
#'    (excluding `force_in` variables) until all diagnostics <= `limit`
#' 6. Returning the pruned data frame
#'
#' **Random Effects**: For mixed models (lme4, glmmTMB), only fixed-effect
#' predictors are considered for pruning. Random-effect structure is preserved
#' exactly as specified in the original formula.
#'
#' **VIF Computation**: Variance Inflation Factors are computed from the
#' fixed-effects design matrix. For categorical predictors, VIF represents
#' the inflation for the entire factor (not individual dummy variables).
#'
#' **Models Without an Intercept**: For a formula that removes the intercept
#' (`y ~ 0 + x1 + x2`), the model is fitted without it, but both criteria are
#' computed as if it were present: from centered predictors, with factors
#' coded by contrasts. The scores therefore equal those of the same formula
#' with an intercept and measure collinearity among the predictors only. They
#' are not the uncentered variance inflation of the no-intercept coefficients,
#' which also grows with the distance of the predictor means from zero.
#'
#' **Condition Number Computation**: The fixed-effects design matrix is
#' centered and scaled (`scale(X, center = TRUE, scale = TRUE)`) and
#' decomposed by SVD. This is a common convention for collinearity screening,
#' but it means the diagnostic does not reflect intercept-related collinearity
#' the way an uncentered decomposition would.
#'
#' A condition index belongs to a principal direction of the design matrix,
#' not to a column, so each predictor is scored through the variance
#' decomposition of Belsley, Kuh and Welsch. Direction \eqn{k} has condition
#' index \eqn{\eta_k = d_{\max}/d_k} and carries a share
#' \eqn{\pi_{jk} = (v_{jk}^2/d_k^2) / \sum_m (v_{jm}^2/d_m^2)} of predictor
#' \eqn{j}'s coefficient variance. The predictor's score is
#' \eqn{\sum_k \pi_{jk}\,\eta_k}, the condition index of the directions its
#' coefficient variance actually sits on. It runs from 1, for a predictor
#' whose variance sits on the best-conditioned direction, up to the overall
#' condition number for one whose variance sits on the worst, so `limit` is
#' read on the familiar condition-index scale. A predictor loading on a
#' numerically singular direction scores `Inf`.
#'
#' The score reflects where a predictor's coefficient variance sits rather
#' than how large it is, so it stays on the condition-index scale rather than
#' the variance-ratio scale of the VIF. `limit` is therefore read differently
#' under the two criteria and the same numeric value does not mean the same
#' thing for both.
#'
#' For a categorical predictor with multiple dummy columns, the score is the
#' maximum across its columns rather than a joint decomposition restricted to
#' that factor's subspace.
#'
#' **Determinism**: The algorithm is deterministic. Ties in diagnostic values
#' are broken by removing the predictor that appears last in the formula.
#'
#' **Marginality**: With `marginality = TRUE`, a term can only be removed if
#' it is not contained in another term still in the model, the rule
#' `stats::drop.scope()` applies for `drop1()` and `step()`. At each step the
#' predictor with the worst diagnostic among those free to leave is removed.
#' When every predictor over the limit is a lower-order term of an
#' interaction that is still present, the interaction containing the worst
#' of them is removed instead (the one with the worst diagnostic if there are
#' several), and the lower-order terms are reconsidered in the next step. A
#' model therefore never keeps `x1:x2` without `x1` and `x2`. A term
#' contained in a `force_in` interaction is retained like the interaction
#' itself. With `marginality = FALSE` every term is removed on its own
#' diagnostic alone.
#'
#' **Force-in Constraints**: If variables in `force_in` violate the diagnostic
#' threshold, the function will error. This ensures that the constraint is
#' feasible before pruning begins.
#'
#' @references
#' Belsley, D. A., Kuh, E. and Welsch, R. E. (1980) *Regression Diagnostics:
#' Identifying Influential Data and Sources of Collinearity*. Wiley, New York.
#'
#' @seealso
#' \code{\link{corrPrune}} for association-based predictor pruning,
#' \code{\link{corrSelect}} for exhaustive subset enumeration.
#'
#' @examples
#' # Linear model with VIF-based pruning
#' data(mtcars)
#' pruned <- modelPrune(mpg ~ ., data = mtcars, engine = "lm", limit = 5)
#' names(pruned)
#'
#' # Force certain predictors to remain
#' pruned <- modelPrune(mpg ~ ., data = mtcars, force_in = "drat", limit = 20)
#'
#' # GLM example (requires family argument). Uses a small predictor set
#' # that avoids quasi-complete separation on this data (unlike `am ~ .`,
#' # which regresses a 32-row binary response on all 10 mtcars predictors).
#' pruned <- modelPrune(vs ~ mpg + wt + hp, data = mtcars, engine = "glm",
#'                      family = binomial(), limit = 5)
#'
#' \dontrun{
#' # Custom engine example (INLA)
#' inla_engine <- list(
#'   name = "inla",
#'   fit = function(formula, data, ...) {
#'     inla::inla(formula = formula, data = data,
#'                family = list(...)$family %||% "gaussian",
#'                control.compute = list(config = TRUE))
#'   },
#'   diagnostics = function(model, fixed_effects) {
#'     scores <- model$summary.fixed[, "sd"]
#'     names(scores) <- rownames(model$summary.fixed)
#'     scores[fixed_effects]
#'   }
#' )
#'
#' pruned <- modelPrune(y ~ x1 + x2 + x3, data = df,
#'                      engine = inla_engine, limit = 0.5)
#' }
#'
#' @importFrom stats as.formula lm model.matrix setNames terms
#' @export
modelPrune <- function(
  formula,
  data,
  engine     = "lm",
  criterion  = "vif",
  limit      = 5,
  force_in   = NULL,
  max_steps  = NULL,
  marginality = TRUE,
  ...
) {

  # ===========================================================================
  # Input validation
  # ===========================================================================

  # Check formula
  if (!inherits(formula, "formula")) {
    stop("'formula' must be a formula object")
  }

  # Check data
  if (!is.data.frame(data)) {
    stop("'data' must be a data.frame")
  }

  # Check engine (character string for built-in, or list for custom)
  is_custom_engine <- FALSE

  if (is.character(engine)) {
    # Built-in engine
    if (length(engine) != 1L) {
      stop("Built-in 'engine' must be a single character string")
    }
    valid_engines <- c("lm", "glm", "lme4", "glmmTMB")
    if (!engine %in% valid_engines) {
      stop(sprintf(
        "Built-in 'engine' must be one of: %s\nFor custom engines, provide a list with 'fit' and 'diagnostics' components.",
        paste(valid_engines, collapse = ", ")
      ))
    }
  } else if (is.list(engine)) {
    # Custom engine
    is_custom_engine <- TRUE

    # Validate required fields
    required_fields <- c("fit", "diagnostics")
    missing <- setdiff(required_fields, names(engine))
    if (length(missing) > 0) {
      stop(sprintf(
        "Custom engine missing required fields: %s\nRequired: 'fit' and 'diagnostics'",
        paste(missing, collapse = ", ")
      ))
    }

    # Validate field types
    if (!is.function(engine$fit)) {
      stop("Custom engine field 'fit' must be a function with signature: function(formula, data, ...)")
    }
    if (!is.function(engine$diagnostics)) {
      stop("Custom engine field 'diagnostics' must be a function with signature: function(model, fixed_effects)")
    }

    # Optional name field
    if (is.null(engine$name)) {
      engine$name <- "custom"
    } else if (!is.character(engine$name) || length(engine$name) != 1L) {
      stop("Custom engine field 'name' must be a single character string")
    }
  } else {
    stop("'engine' must be either:\n  - A character string ('lm', 'glm', 'lme4', 'glmmTMB')\n  - A list with 'fit' and 'diagnostics' functions")
  }

  # Check criterion (only for built-in engines)
  valid_criteria <- c("vif", "condition_number")
  if (!is_custom_engine) {
    if (!is.character(criterion) || length(criterion) != 1L) {
      stop("'criterion' must be a single character string")
    }
    if (!criterion %in% valid_criteria) {
      stop(sprintf("For built-in engines, criterion must be one of: %s",
                   paste(valid_criteria, collapse = ", ")))
    }
  } else {
    # For custom engines, criterion is ignored (diagnostics come from engine)
    if (!missing(criterion) && criterion != "vif") {
      message("Note: 'criterion' parameter is ignored for custom engines (diagnostics computed by engine$diagnostics)")
    }
  }

  # Check limit. A bare `NA` (logical, not numeric) still counts as "a single
  # missing value" here rather than "wrong type" -- so the second guard, not
  # the first, is what catches it.
  if (length(limit) != 1L || (!is.numeric(limit) && !is.na(limit))) {
    stop("'limit' must be a single numeric value")
  }
  if (is.na(limit) || limit <= 0) {
    stop("'limit' must be positive and non-missing")
  }

  # Check force_in
  if (!is.null(force_in)) {
    if (!is.character(force_in)) {
      stop("'force_in' must be a character vector of variable names")
    }
  }

  # Check max_steps
  if (!is.null(max_steps)) {
    if (!is.numeric(max_steps) || length(max_steps) != 1L) {
      stop("'max_steps' must be a single numeric value or NULL")
    }
    if (is.na(max_steps) || max_steps < 1) {
      stop("'max_steps' must be >= 1")
    }
  }

  # Check marginality
  if (!is.logical(marginality) || length(marginality) != 1L || is.na(marginality)) {
    stop("'marginality' must be TRUE or FALSE")
  }

  # ===========================================================================
  # Resolve arguments forwarded to the fitting function
  # ===========================================================================

  # A model-frame argument that names columns of `data` is evaluated in
  # `data`, the way model.frame() evaluates it for a direct lm() call. Every
  # other argument is forced as an ordinary promise, in the environment it
  # was written in.
  dot_exprs <- as.list(substitute(list(...)))[-1L]
  dots <- vector("list", length(dot_exprs))
  names(dots) <- names(dot_exprs)
  data_expr <- substitute(data)
  for (i in seq_along(dot_exprs)) {
    in_data <- !is.null(names(dot_exprs)) &&
      names(dot_exprs)[i] %in% .model_frame_args &&
      .refers_to_columns(dot_exprs[[i]], names(data))
    dots[i] <- list(if (in_data) eval(dot_exprs[[i]], data, parent.frame()) else ...elt(i))
  }

  # ===========================================================================
  # Engine availability check (built-in engines only)
  # ===========================================================================

  if (!is_custom_engine) {
    if (engine == "lme4") {
      if (!requireNamespace("lme4", quietly = TRUE)) {
        stop("Engine 'lme4' requires the lme4 package to be installed.\n",
             "Install it with: install.packages('lme4')")
      }
    }

    if (engine == "glmmTMB") {
      if (!requireNamespace("glmmTMB", quietly = TRUE)) {
        stop("Engine 'glmmTMB' requires the glmmTMB package to be installed.\n",
             "Install it with: install.packages('glmmTMB')")
      }
    }
  }

  # ===========================================================================
  # Parse formula and extract fixed effects
  # ===========================================================================

  parsed <- .parse_formula(formula, data)
  response_var <- parsed$response
  response_vars <- parsed$response_vars
  fixed_effects <- parsed$fixed_effects
  has_random <- parsed$has_random

  # A formula with zero fixed-effect terms (e.g. `y ~ (1|group)`, valid
  # lme4/glmmTMB syntax) has nothing for VIF/condition-number pruning to act
  # on; catch this here with a modelPrune-specific message rather than
  # letting it fall through to .rebuild_formula()'s generic internal error
  # on the first fit attempt.
  if (length(fixed_effects) == 0L) {
    stop("'formula' has no fixed-effect predictors to prune. ",
         "modelPrune() requires at least one fixed effect (random-effect-only formulas, ",
         "e.g. `y ~ (1|group)`, are not supported).")
  }

  # Validate force_in against fixed effects
  if (!is.null(force_in)) {
    missing_vars <- setdiff(force_in, fixed_effects)
    if (length(missing_vars) > 0) {
      stop(sprintf(
        "'force_in' variable(s) not found in fixed effects: %s",
        paste(missing_vars, collapse = ", ")
      ))
    }
  }

  # ===========================================================================
  # Initial model fit
  # ===========================================================================

  current_fixed <- fixed_effects
  current_formula <- .rebuild_formula(
    response_var, current_fixed, parsed$random_effects,
    offsets = parsed$offsets, has_intercept = parsed$has_intercept, env = parsed$env
  )

  fit_result <- .fit_model(current_formula, data, engine, dots, data_expr, dot_exprs)
  model <- fit_result$model

  # ===========================================================================
  # Compute initial diagnostics
  # ===========================================================================

  diagnostics <- .compute_diagnostics(model, engine, criterion, current_fixed)

  # ===========================================================================
  # Feasibility check for force_in
  # ===========================================================================

  if (!is.null(force_in)) {
    force_in_diags <- diagnostics[force_in]

    # An undefined diagnostic (e.g. a predictor whose design-matrix columns
    # couldn't be identified) is not a "no violation" -- surface it explicitly
    # rather than letting it fall through to which.max()/sprintf() on an
    # all-NA vector, which previously raised a blank, contentless error.
    na_vars <- force_in[is.na(force_in_diags)]
    if (length(na_vars) > 0) {
      stop(sprintf(
        "The '%s' diagnostic is undefined for 'force_in' variable(s): %s.",
        criterion, paste(na_vars, collapse = ", ")
      ))
    }

    violations <- force_in_diags[force_in_diags > limit]

    if (length(violations) > 0) {
      worst_var <- names(violations)[which.max(violations)]
      worst_val <- violations[worst_var]

      stop(sprintf(
        "Variables in 'force_in' violate the criterion threshold.\nExample: '%s' has %s = %.2f > %.2f",
        worst_var, criterion, worst_val, limit
      ))
    }
  }

  # ===========================================================================
  # Pruning loop
  # ===========================================================================

  removed_vars <- character(0)
  step <- 0

  while (TRUE) {
    # Check stopping conditions
    if (!is.null(max_steps) && step >= max_steps) {
      warning(sprintf("Reached max_steps = %d. Some diagnostics may still exceed limit.", max_steps))
      break
    }

    # Find violations (exclude NA and Inf values)
    valid_diagnostics <- diagnostics[!is.na(diagnostics) & is.finite(diagnostics)]
    violations <- valid_diagnostics[valid_diagnostics > limit]

    if (length(violations) == 0) {
      # Check if there are any NA or Inf diagnostics that we need to handle
      invalid_diagnostics <- diagnostics[is.na(diagnostics) | is.infinite(diagnostics)]
      if (length(invalid_diagnostics) > 0) {
        # Remove variables with invalid diagnostics
        violations <- invalid_diagnostics
      } else {
        # All diagnostics satisfy threshold
        break
      }
    }

    # Term to remove: the worst violating term that may leave the model, or
    # the interaction that has to leave before it can.
    worst_var <- .select_term_to_remove(
      violations, diagnostics, current_fixed, force_in,
      if (marginality) parsed$contained_in
    )

    if (is.null(worst_var)) {
      # Check if we're trying to remove everything (all variables have NA/Inf)
      if (all(is.na(diagnostics) | is.infinite(diagnostics))) {
        warning("All diagnostic values are NA or Inf. Cannot compute VIF properly. Stopping pruning.")
        break
      }
      held_by_force_in <- marginality &&
        any(parsed$contained_in[current_fixed, intersect(force_in, current_fixed)])
      stop("Cannot satisfy criterion: only force_in variables remain and they violate the threshold",
           if (held_by_force_in) " (a term contained in a force_in interaction is retained with it)")
    }

    # If we would remove all variables, stop instead
    if (length(current_fixed) - 1 < 1) {
      warning("Pruning would remove all predictors. Stopping with current set.")
      break
    }

    # Remove worst variable
    current_fixed <- setdiff(current_fixed, worst_var)
    removed_vars <- c(removed_vars, worst_var)

    # Refit model
    current_formula <- .rebuild_formula(
      response_var, current_fixed, parsed$random_effects,
      offsets = parsed$offsets, has_intercept = parsed$has_intercept, env = parsed$env
    )
    fit_result <- .fit_model(current_formula, data, engine, dots, data_expr, dot_exprs)
    model <- fit_result$model

    # Recompute diagnostics
    diagnostics <- .compute_diagnostics(model, engine, criterion, current_fixed)

    step <- step + 1
  }

  # ===========================================================================
  # Final output
  # ===========================================================================

  # Extract relevant columns from data. Use the bare variable name(s)
  # referenced by the response (not `response_var`, which may be a full
  # expression like "log(mpg)" and is not itself a column of `data`) and,
  # analogously, the bare variable names referenced by each surviving fixed
  # term (not `current_fixed` itself, which holds raw term labels like
  # "poly(disp, 2)" or "cyl:disp" and is not itself a column of `data`).
  # Random-effect terms (e.g. "1 | site", "x | subject") are included too, so
  # a mixed-model result stays directly refittable via `reformulate()` against
  # the returned data.frame, not just via `attr(., "final_model")`.
  fixed_vars <- unique(unlist(lapply(current_fixed, function(term) all.vars(str2lang(term)))))
  random_vars <- unique(unlist(lapply(parsed$random_effects, function(term) all.vars(str2lang(term)))))
  offset_vars <- unique(unlist(lapply(parsed$offsets, function(term) all.vars(str2lang(term)))))
  # A formula may also reference objects that live outside `data` (a vector
  # or a constant in the formula's environment); only columns of `data` can
  # be returned.
  all_vars <- intersect(unique(c(response_vars, fixed_vars, random_vars, offset_vars)), names(data))
  data_pruned <- data[, all_vars, drop = FALSE]

  # Add attributes
  attr(data_pruned, "selected_vars") <- current_fixed
  attr(data_pruned, "removed_vars") <- removed_vars
  attr(data_pruned, "engine") <- if (is_custom_engine) engine$name else engine
  attr(data_pruned, "criterion") <- if (is_custom_engine) "custom" else criterion
  attr(data_pruned, "limit") <- limit
  attr(data_pruned, "final_model") <- model
  attr(data_pruned, "n_vars_original") <- length(fixed_effects)
  attr(data_pruned, "n_vars_selected") <- length(current_fixed)

  return(data_pruned)
}

# ===========================================================================
# Helper functions
# ===========================================================================

#' Parse formula to extract fixed and random effects
#' @noRd
.parse_formula <- function(formula, data) {
  # Extract terms
  terms_obj <- terms(formula, data = data)

  # Get response variable. Keep the full expression (e.g. "log(mpg)") as a
  # string for rebuilding the formula -- as.character() on a call node (any
  # transformed response) returns a multi-element vector of its parts (e.g.
  # c("log", "mpg")), silently corrupting downstream formula construction.
  # Separately record the bare variable name(s) actually referenced (e.g.
  # "mpg", or both sides of "y1/y2 ~ .") for extracting columns from `data`.
  response <- paste(deparse(formula[[2]]), collapse = " ")
  response_vars <- all.vars(formula[[2]])

  # Get all term labels
  all_terms <- attr(terms_obj, "term.labels")

  # Separate random effects from fixed effects
  # Random effects contain "|" character
  is_random <- grepl("\\|", all_terms)
  random_effects <- all_terms[is_random]
  fixed_effects <- all_terms[!is_random]

  # offset() terms and a removed intercept are part of the model the caller
  # specified but are not term labels, so they are recorded separately and
  # carried into every refit by .rebuild_formula(). attr(, "offset") indexes
  # attr(, "variables"), whose first element is the `list` call head.
  offset_idx <- attr(terms_obj, "offset")
  offsets <- vapply(
    as.list(attr(terms_obj, "variables"))[-1L][offset_idx],
    function(v) paste(deparse(v, width.cutoff = 500L), collapse = " "),
    character(1)
  )

  # contained_in[a, b] is TRUE when fixed-effect term `a` is marginal to term
  # `b`: every variable of `a` also appears in `b` (x1 in x1:x2). Read from
  # the terms object's variable-by-term incidence matrix, as
  # stats::drop.scope() does.
  incidence <- attr(terms_obj, "factors")[, fixed_effects, drop = FALSE] > 0
  contained_in <- crossprod(incidence * 1) == colSums(incidence)
  diag(contained_in) <- FALSE

  list(
    response = response,
    response_vars = response_vars,
    fixed_effects = fixed_effects,
    contained_in = contained_in,
    random_effects = random_effects,
    has_random = length(random_effects) > 0,
    offsets = offsets,
    has_intercept = attr(terms_obj, "intercept") == 1L,
    env = environment(formula)
  )
}

#' Rebuild formula from components. Everything other than `fixed_effects`
#' (response, random effects, offset() terms, a removed intercept, the
#' formula environment) is carried over from the caller's formula unchanged,
#' so a refit differs from the caller's model only in the pruned terms.
#' @noRd
.rebuild_formula <- function(response, fixed_effects, random_effects = NULL,
                             offsets = character(), has_intercept = TRUE,
                             env = parent.frame()) {
  if (length(fixed_effects) == 0) {
    stop("Cannot build formula with no fixed effects")
  }

  # Build right-hand side
  rhs <- paste(fixed_effects, collapse = " + ")

  if (!is.null(random_effects) && length(random_effects) > 0) {
    # `random_effects` comes from .parse_formula()'s term.labels extraction,
    # which strips the parens `terms()` treats as pure grouping (e.g.
    # "(1 | group)" becomes "1 | group"). Re-wrapping each term in parens is
    # required, not cosmetic: `|` has lower precedence than `+`, so pasting
    # unparenthesized bar terms back onto the fixed-effect side changes what
    # they mean to lme4/glmmTMB's formula parser (a single "1 | group" term
    # happens to still parse close enough to fit without erroring, silently
    # turning a random intercept into an unintended random-slopes model; two
    # or more terms, e.g. "1 | subject" and "1 | site", collide outright and
    # lme4 raises "model frame and formula mismatch in model.matrix()").
    rhs <- paste(c(rhs, paste0("(", random_effects, ")")), collapse = " + ")
  }

  rhs <- paste(c(if (!has_intercept) "0", rhs, offsets), collapse = " + ")

  # The rebuilt formula keeps the caller's formula environment: model-frame
  # construction looks up anything not found in `data` (a user-defined
  # transformation function, a vector outside `data`) there.
  as.formula(paste(response, "~", rhs), env = env)
}

#' Orders diagnostic values from worst to best: undefined (NA) and infinite
#' values first, then decreasing; ties go to the term that appears later in
#' the formula. Returns indices into `values`, which is in formula order.
#' @noRd
.worst_first <- function(values) {
  finite <- is.finite(values)
  order(finite, -ifelse(finite, values, 0), -seq_along(values))
}

#' Picks the term the pruning loop removes next, or NULL when none of the
#' violating terms can leave the model.
#'
#' `violations` holds the diagnostics of the terms over the limit and
#' `diagnostics` those of every term in `current_fixed`, both in formula
#' order. Terms named in `force_in` never leave. With `contained_in = NULL`
#' the worst violating term is returned.
#'
#' With `contained_in` supplied (the term containment matrix from
#' .parse_formula()), a term marginal to another term still in the model
#' cannot leave before it, as in stats::drop.scope(). The worst violating
#' term that is free to leave is returned. When every violating term is held
#' by an interaction, the interaction holding the worst of them has to go
#' first: of the terms containing it that are themselves contained in no
#' other remaining term, the one with the worst diagnostic is returned. A
#' violating term held by a `force_in` interaction is passed over.
#' @noRd
.select_term_to_remove <- function(violations, diagnostics, current_fixed, force_in,
                                   contained_in = NULL) {
  candidates <- setdiff(names(violations)[.worst_first(violations)], force_in)
  if (is.null(contained_in)) {
    return(if (length(candidates) > 0L) candidates[1L])
  }

  held <- contained_in[current_fixed, current_fixed, drop = FALSE]
  is_marginal <- setNames(apply(held, 1L, any), current_fixed)

  free <- candidates[!is_marginal[candidates]]
  if (length(free) > 0L) return(free[1L])

  for (candidate in candidates) {
    containing <- current_fixed[held[candidate, ]]
    if (any(containing %in% force_in)) next
    top <- containing[!is_marginal[containing]]
    return(top[.worst_first(diagnostics[top])[1L]])
  }
  NULL
}

#' Arguments the fitting functions evaluate as part of the model frame, i.e.
#' in `data` before the calling environment.
#' @noRd
.model_frame_args <- c("weights", "subset", "offset", "etastart", "mustart")

#' Whether evaluating `expr` looks up one of `columns` as a variable. Function
#' names and the name on the right of `$` or `@` are not variable lookups.
#' @noRd
.refers_to_columns <- function(expr, columns) {
  if (is.symbol(expr)) return(as.character(expr) %in% columns)
  if (!is.call(expr)) return(FALSE)

  head <- expr[[1L]]
  args <- as.list(expr)[-1L]
  if (is.symbol(head) && as.character(head) %in% c("$", "@")) args <- args[1L]

  (is.call(head) && .refers_to_columns(head, columns)) ||
    any(vapply(args, .refers_to_columns, logical(1), columns = columns))
}

#' Fit model using specified engine. `dots` holds the already-evaluated
#' additional arguments for the fitting function; `data_expr` and `dot_exprs`
#' are the expressions the caller wrote for `data` and for each of `dots`,
#' which a built-in engine's model records in its call.
#' @noRd
.fit_model <- function(formula, data, engine, dots = list(),
                       data_expr = substitute(data), dot_exprs = dots) {
  # Determine if custom engine
  is_custom <- is.list(engine)
  engine_name <- if (is_custom) engine$name else engine

  model <- tryCatch({
    if (is_custom) {
      # Custom engine: fit(formula, data, ...), matched by position since
      # only the order of its first two parameters is part of the contract
      .call_fitter(engine$fit, formula, data, dots, arg_names = NULL)
    } else {
      # Built-in engine
      fitter <- switch(engine,
        lm = quote(stats::lm),
        glm = quote(stats::glm),
        # glmer for GLMMs (a `family` was supplied), lmer for LMMs
        lme4 = if ("family" %in% names(dots)) quote(lme4::glmer) else quote(lme4::lmer),
        glmmTMB = quote(glmmTMB::glmmTMB)
      )
      .restore_call(.call_fitter(fitter, formula, data, dots),
                    formula, data_expr, dot_exprs)
    }
  }, error = function(e) {
    stop(sprintf("Model fitting with engine '%s' failed: %s", engine_name, e$message))
  })

  list(model = model)
}

#' Calls a fitting function (`fitter`, a quoted `pkg::fun` or a function) on
#' `formula` and `data`, forwarding the already-evaluated `dots`. `arg_names`
#' names the formula and data arguments in the call; NULL passes them by
#' position.
#'
#' The fitting functions build their model frame by re-evaluating their own
#' matched call, and `model.frame()` evaluates the arguments that belong to
#' the model frame (`weights`, `subset`, `na.action`, `offset`) in `data` and
#' then in the formula's environment. A `...` argument forwarded as
#' `fitter(formula, data = data, ...)` reaches that evaluation as `..1`, which
#' has no meaning in the formula's environment. The call is therefore built
#' with each forwarded argument written as a variable (see .dot_symbols())
#' placed in an environment that sits between the formula and its original
#' environment, where both evaluations can resolve it.
#' @noRd
.call_fitter <- function(fitter, formula, data, dots, arg_names = c("formula", "data")) {
  call_env <- new.env(parent = environment(formula))

  if (length(dots) > 0L) {
    dots_env <- list2env(setNames(dots, .dot_symbols(dots)), parent = environment(formula))
    environment(formula) <- dots_env
    parent.env(call_env) <- dots_env
  }

  call_env$.fit_formula <- formula
  call_env$.fit_data <- data
  if (is.function(fitter)) {
    call_env$.fit_fun <- fitter
    fitter <- quote(.fit_fun)
  }

  dot_args <- setNames(lapply(.dot_symbols(dots), as.name), names(dots))

  model_args <- setNames(list(quote(.fit_formula), quote(.fit_data)), arg_names)
  eval(as.call(c(list(fitter), model_args, dot_args)), call_env)
}

#' Variable names under which .call_fitter() passes each forwarded argument.
#' @noRd
.dot_symbols <- function(dots) sprintf(".fit_dot%d", seq_along(dots))

#' Rewrites the call a model fitted by .call_fitter() has recorded, replacing
#' the variables .call_fitter() passes its arguments in by `formula` and the
#' expressions the caller wrote. `update()`, `step()` and `model.frame()`
#' re-evaluate that call outside .call_fitter(), where only the caller's
#' expressions have a meaning.
#' @noRd
.restore_call <- function(model, formula, data_expr, dot_exprs) {
  written <- c(list(.fit_data = data_expr),
               setNames(dot_exprs, .dot_symbols(dot_exprs)))
  args <- lapply(as.list(stats::getCall(model)), function(arg) {
    if (is.symbol(arg) && as.character(arg) %in% names(written)) {
      written[[as.character(arg)]]
    } else {
      arg
    }
  })
  args$formula <- formula

  if (isS4(model)) model@call <- as.call(args) else model$call <- as.call(args)
  model
}

#' Compute diagnostics for fixed effects
#' @noRd
.compute_diagnostics <- function(model, engine, criterion, fixed_effects) {
  # Determine if custom engine
  is_custom <- is.list(engine)

  if (is_custom) {
    # Custom engine: use user-provided diagnostics function
    engine_name <- engine$name

    diagnostics <- tryCatch({
      engine$diagnostics(model, fixed_effects)
    }, error = function(e) {
      stop(sprintf("Custom engine '%s' diagnostics computation failed: %s",
                   engine_name, e$message))
    })

    # Validate output
    if (!is.numeric(diagnostics)) {
      stop(sprintf(
        "Custom engine '%s' diagnostics function must return a numeric vector, got: %s",
        engine_name, class(diagnostics)[1]
      ))
    }

    # Check names before length (more specific error)
    if (is.null(names(diagnostics))) {
      # If no names and wrong length, report length error
      if (length(diagnostics) != length(fixed_effects)) {
        stop(sprintf(
          "Custom engine '%s' diagnostics function must return exactly %d value(s) (one per fixed effect), got %d",
          engine_name, length(fixed_effects), length(diagnostics)
        ))
      }
      # Has correct length but no names
      stop(sprintf(
        "Custom engine '%s' diagnostics function must return a named vector with names matching fixed effects",
        engine_name
      ))
    }

    # Has names - check they match
    missing_names <- setdiff(fixed_effects, names(diagnostics))
    if (length(missing_names) > 0) {
      stop(sprintf(
        "Custom engine '%s' diagnostics output missing names for: %s",
        engine_name, paste(missing_names, collapse = ", ")
      ))
    }

    # Check length last (after name validation)
    if (length(diagnostics) != length(fixed_effects)) {
      stop(sprintf(
        "Custom engine '%s' diagnostics function must return exactly %d value(s) (one per fixed effect), got %d",
        engine_name, length(fixed_effects), length(diagnostics)
      ))
    }

    # Return in correct order
    diagnostics[fixed_effects]

  } else {
    # Built-in engine
    if (criterion == "vif") {
      .compute_vif(model, engine, fixed_effects)
    } else if (criterion == "condition_number") {
      # Condition number for each variable's contribution to multicollinearity
      # Uses eigenvalue decomposition of scaled design matrix
      .compute_condition_indices(model, engine, fixed_effects)
    } else {
      stop(sprintf("Built-in criterion '%s' not implemented", criterion))
    }
  }
}

#' Flags design-matrix columns that are constant (zero variance). A constant
#' column makes both VIF's surrogate R^2 (0/0 in exact arithmetic) and
#' condition_number's `scale()` step (division by a zero SD) produce
#' floating-point noise instead of the documented undefined (NA) result, so
#' both diagnostics need to detect and gate on this before scoring.
#' @noRd
.zero_variance_cols <- function(X) {
  tol <- sqrt(.Machine$double.eps)
  apply(X, 2, function(col) {
    rng <- range(col)
    (rng[2] - rng[1]) < tol * max(1, abs(mean(col)))
  })
}

#' Compute VIF for fixed effects
#' @noRd
.compute_vif <- function(model, engine, fixed_effects) {
  # Determine engine string (handle both string and list inputs)
  engine_str <- if (is.list(engine)) "custom" else engine

  # Extract fixed-effects design matrix (intercept already removed, with
  # `assign` kept aligned to the remaining columns)
  X <- .extract_design_matrix(model, engine_str)

  if (ncol(X) == 0) {
    warning(sprintf(
      "Design matrix has no columns after removing intercept. Engine: %s, Fixed effects: %s",
      engine_str, paste(fixed_effects, collapse = ", ")
    ))
    return(setNames(rep(NA, length(fixed_effects)), fixed_effects))
  }

  # A non-finite entry (Inf/-Inf/NaN) anywhere in the design matrix means the
  # model/data is corrupted, not merely collinear -- stats::cor()/det() would
  # silently propagate it into NaN correlations rather than erroring, which
  # would be indistinguishable from genuine perfect collinearity (also a
  # NaN-determinant case). Surface it explicitly as a computation failure
  # instead, matching the tryCatch error path below.
  if (!all(is.finite(X))) {
    warning("VIF computation failed: design matrix contains non-finite values (Inf/-Inf/NaN).")
    return(setNames(rep(NA, length(fixed_effects)), fixed_effects))
  }

  zero_var <- .zero_variance_cols(X)

  # Handle edge case: single predictor. Still subject to the same
  # constant-predictor contract as the multi-predictor path below (NA, not a
  # "perfect" 1.0, when that lone predictor is constant).
  if (ncol(X) == 1) {
    return(setNames(if (zero_var[1]) NA_real_ else 1.0, fixed_effects))
  }

  # Generalized VIF (Fox & Monette 1992): for a term occupying columns `idx`
  # among all p non-constant design columns, GVIF = det(R[idx,idx]) *
  # det(R[-idx,-idx]) / det(R), where R is the correlation matrix of all
  # non-constant columns. This reduces to the classic 1/(1-R^2) formula when
  # `idx` is a single column, and -- unlike averaging a multi-column term's
  # dummy columns into one vector -- correctly captures collinearity for
  # multi-level factors, matching car::vif()'s GVIF.
  nonconst_cols <- colnames(X)[!zero_var]
  R_full <- if (length(nonconst_cols) >= 2) stats::cor(X[, nonconst_cols, drop = FALSE]) else NULL

  .map_fixed_effects_by_columns(
    X, model, engine_str, fixed_effects,
    score_fn = function(pred, matching_cols) {
      # A constant predictor has an undefined VIF -- return NA directly
      # rather than letting the determinant ratio below land on
      # floating-point noise close to (but not exactly) 0/0.
      if (any(zero_var[matching_cols])) return(NA)

      other_cols <- setdiff(nonconst_cols, matching_cols)
      if (length(other_cols) == 0) return(1.0)  # No other predictors

      tryCatch({
        det_own   <- det(R_full[matching_cols, matching_cols, drop = FALSE])
        det_other <- det(R_full[other_cols, other_cols, drop = FALSE])
        det_full  <- det(R_full)
        gvif <- (det_own * det_other) / det_full

        if (is.na(gvif) || !is.finite(gvif) || gvif < 0) Inf else gvif
      }, error = function(e) {
        warning(sprintf("VIF computation failed for '%s': %s", pred, e$message))
        NA
      })
    },
    on_missing = function(pred) {
      avail_cols <- paste(colnames(X), collapse = ", ")
      warning(sprintf(
        "Could not find columns for predictor '%s' in design matrix. Available columns: %s",
        pred, avail_cols
      ))
      NA
    }
  )
}

#' Resolves each fixed effect to its design-matrix columns (via
#' .design_columns_for_predictor()) and applies `score_fn(pred,
#' matching_cols)` to compute its diagnostic value, or `on_missing(pred)`
#' when no columns resolve. Shared by .compute_vif() and
#' .compute_condition_indices(), which differ only in how they turn a
#' predictor's resolved columns into a single diagnostic number.
#' @noRd
.map_fixed_effects_by_columns <- function(X, model, engine_str, fixed_effects, score_fn, on_missing) {
  term_labels <- attr(.terms_for_engine(model, engine_str), "term.labels")
  assign_vec <- attr(X, "assign")

  result <- numeric(length(fixed_effects))
  names(result) <- fixed_effects

  for (i in seq_along(fixed_effects)) {
    pred <- fixed_effects[i]
    matching_cols <- .design_columns_for_predictor(X, term_labels, assign_vec, pred)

    result[i] <- if (length(matching_cols) == 0) {
      on_missing(pred)
    } else {
      score_fn(pred, matching_cols)
    }
  }

  result
}

#' Terms object used to build a fitted model's design matrix, per engine, so
#' design-matrix columns can be mapped back to fixed-effect terms via
#' `attr(X, "assign")` instead of matching on column name strings.
#' @noRd
.terms_for_engine <- function(model, engine) {
  switch(engine,
    glmmTMB = stats::terms(model$modelInfo$terms$cond$fixed),
    stats::terms(model)
  )
}

#' Order-free identity of a term label: the components of an interaction,
#' sorted. `terms()` writes an interaction's components in the order their
#' variables first appear in the formula, so the same term is labelled
#' "x1:x2" in `y ~ x1 + x2 + x1:x2` and "x2:x1" in `y ~ x2 + x1:x2`.
#' @noRd
.term_key <- function(label) {
  components <- function(e) {
    if (is.call(e) && identical(e[[1L]], quote(`:`))) {
      c(components(e[[2L]]), components(e[[3L]]))
    } else {
      paste(deparse(e, width.cutoff = 500L), collapse = " ")
    }
  }
  paste(sort(components(str2lang(label)), method = "radix"), collapse = ":")
}

#' Design-matrix columns belonging to a fixed-effect term, resolved via
#' `attr(X, "assign")` (which `stats::model.matrix()` sets to the 1-based
#' position of each column's originating term in `term_labels`). This is
#' exact regardless of term name collisions -- unlike a name-prefix match
#' (e.g. `grep("^x1", ...)`), which also matches an unrelated "x10" column.
#' Terms are compared by .term_key(), since a refit without one of an
#' interaction's main effects can label the interaction in a different order.
#' @noRd
.design_columns_for_predictor <- function(X, term_labels, assign_vec, pred) {
  term_idx <- match(.term_key(pred), vapply(term_labels, .term_key, character(1)))
  if (is.na(term_idx)) return(character(0))
  colnames(X)[assign_vec == term_idx]
}

#' Design matrix used for the collinearity diagnostics of a model whose
#' formula removes the intercept. Without an intercept, `model.matrix()`
#' codes the first factor with one indicator column per level; those columns
#' sum to a constant, so after the centering both diagnostics apply they are
#' exactly linearly dependent and every predictor would score `Inf`. The
#' diagnostics are therefore computed on the coding the same terms get with
#' an intercept (`matrix_as_fitted` is returned unchanged when the model has
#' one), which measures collinearity among the predictors themselves. The
#' contrasts of the fit are kept, since condition indices depend on them.
#' @noRd
.model_matrix_with_intercept <- function(model_terms, frame, matrix_as_fitted) {
  if (attr(model_terms, "intercept") == 1L) return(matrix_as_fitted)
  attr(model_terms, "intercept") <- 1L
  stats::model.matrix(model_terms, frame,
                      contrasts.arg = attr(matrix_as_fitted, "contrasts"))
}

#' Extract fixed-effects design matrix from model
#' @noRd
.extract_design_matrix <- function(model, engine) {
  # lm, glm, and lme4 fits share the same extraction path: stats::model.matrix()
  # (used in preference to lme4::getME(), which can have issues with model
  # subsetting). Only glmmTMB needs its own path, since its conditional-model
  # design matrix isn't reachable via model.matrix(model) directly.
  X <- switch(engine,
    lm = ,
    glm = ,
    lme4 = .model_matrix_with_intercept(stats::terms(model), stats::model.frame(model),
                                        stats::model.matrix(model)),
    glmmTMB = {
      # For glmmTMB, extract conditional component design matrix
      fixed_terms <- stats::terms(model$modelInfo$terms$cond$fixed)
      .model_matrix_with_intercept(fixed_terms, model$frame,
                                   stats::model.matrix(fixed_terms, model$frame,
                                                       contrasts.arg = model$modelInfo$contrasts))
    },
    # Default case for unrecognized engines
    {
      warning(sprintf("Unknown engine '%s' in .extract_design_matrix, using stats::model.matrix", engine))
      stats::model.matrix(model)
    }
  )

  # Check if X is NULL (switch returned NULL for unmatched case)
  if (is.null(X)) {
    stop(sprintf("Design matrix extraction returned NULL for engine '%s'", engine))
  }

  # Ensure column names exist (some methods may return unnamed matrices)
  if (is.null(colnames(X))) {
    colnames(X) <- paste0("V", seq_len(ncol(X)))
  }

  # Drop the intercept column (if present) while keeping `assign` aligned with
  # the remaining columns. Plain `[` subsetting on a matrix silently drops
  # custom attributes like "assign", so it must be subset in parallel here --
  # not left to callers, who would otherwise each need to remember to do this.
  assign_vec <- attr(X, "assign")
  if ("(Intercept)" %in% colnames(X)) {
    keep <- colnames(X) != "(Intercept)"
    if (!is.null(assign_vec)) assign_vec <- assign_vec[keep]
    X <- X[, keep, drop = FALSE]
  }
  attr(X, "assign") <- assign_vec

  X
}

#' Per-predictor condition-index scores from a design-matrix SVD
#'
#' `svd()$d` holds the singular values of the whole design matrix, so its k-th
#' entry describes the k-th principal direction, not the k-th column. Pairing
#' the two by position gives each predictor the condition index of whichever
#' direction happens to share its position, which always puts the overall
#' condition number `max(d)/min(d)` on the last column of the design matrix,
#' whatever the collinearity structure actually is.
#'
#' Belsley, Kuh and Welsch instead attribute a direction to the predictors
#' whose coefficient variance it carries. Direction k has condition index
#' `eta_k = max(d)/d_k` and contributes `phi_jk = v_jk^2 / d_k^2` to the
#' variance of coefficient j; normalising within a predictor,
#' `pi_jk = phi_jk / sum_m phi_jm`, gives the share of predictor j's
#' coefficient variance that direction k carries. The score returned here is
#' `sum_k pi_jk * eta_k`, the condition index of the directions predictor j's
#' variance actually sits on. It runs from 1 (variance concentrated on the
#' best-conditioned direction) to the overall condition number (concentrated
#' on the worst), and depends only on *where* a predictor's variance sits, not
#' on how large it is -- which is what keeps it a distinct diagnostic from the
#' VIF rather than a monotone rescaling of one.
#'
#' A numerically singular direction makes the coefficient variance of every
#' predictor loading on it unbounded, so those predictors score `Inf`. The
#' rest are scored on the remaining directions, which is what the general
#' formula gives them anyway: their loading on a singular direction is zero.
#' @noRd
.condition_index_scores <- function(svd_result, col_names, n_rows) {
  d <- svd_result$d
  V <- svd_result$v

  # Rank tolerance in the usual max(d) * eps * max(dim) form, and a separate
  # tolerance for squared loadings, which are dimensionless rather than on
  # the scale of the singular values.
  sv_tol   <- max(d) * .Machine$double.eps * max(n_rows, length(d))
  load_tol <- sqrt(.Machine$double.eps)

  singular <- d <= sv_tol
  scores <- rep(Inf, length(col_names))

  if (!all(singular)) {
    d_ok <- d[!singular]
    eta <- max(d) / d_ok
    phi <- sweep(V[, !singular, drop = FALSE]^2, 2, d_ok^2, "/")
    scores <- as.vector((phi / rowSums(phi)) %*% eta)
  }

  if (any(singular)) {
    scores[rowSums(V[, singular, drop = FALSE]^2) > load_tol] <- Inf
  }

  setNames(scores, col_names)
}

#' Compute condition indices for fixed effects
#' @noRd
.compute_condition_indices <- function(model, engine, fixed_effects) {
  # Determine engine string (handle both string and list inputs)
  engine_str <- if (is.list(engine)) "custom" else engine

  # Extract fixed-effects design matrix (intercept already removed, with
  # `assign` kept aligned to the remaining columns)
  X <- .extract_design_matrix(model, engine_str)

  # Check if X became empty
  if (ncol(X) == 0) {
    warning("Design matrix has no columns after removing intercept.")
    return(setNames(rep(NA, length(fixed_effects)), fixed_effects))
  }

  # Constant columns give `scale()` a zero SD to divide by, producing an
  # all-NaN column that fails `svd()` -- as a fallback that used to return
  # Inf for *every* predictor, not just the constant one. Exclude them from
  # the SVD input so the remaining, well-behaved predictors still get a real
  # condition index; the constant predictor itself is scored NA below,
  # matching VIF's documented undefined-for-constant-predictor contract.
  zero_var <- .zero_variance_cols(X)

  # Handle edge case: single predictor. Still subject to the same
  # constant-predictor contract as the multi-predictor path below (NA, not a
  # "perfect" 1.0, when that lone predictor is constant).
  if (ncol(X) == 1) {
    return(setNames(if (zero_var[1]) NA_real_ else 1.0, fixed_effects))
  }

  X_use <- X[, !zero_var, drop = FALSE]

  condition_indices <- NULL
  if (ncol(X_use) == 1) {
    condition_indices <- setNames(1.0, colnames(X_use))
  } else if (ncol(X_use) >= 2) {
    # Scale columns to unit length (required for proper condition number)
    X_scaled <- scale(X_use, center = TRUE, scale = TRUE)

    svd_result <- tryCatch(svd(X_scaled), error = function(e) NULL)

    if (is.null(svd_result)) {
      warning("SVD failed for design matrix.")
    } else if (length(svd_result$d) < ncol(X_use)) {
      # Fewer singular values than columns (n < p): part of the column space
      # is never resolved, so the null directions that carry the collinearity
      # are not in `v` at all and no per-predictor score can be read off.
      warning("Design matrix has fewer rows than columns; condition indices are undefined.")
    } else {
      condition_indices <- .condition_index_scores(svd_result, colnames(X_use), nrow(X_scaled))
    }
  }

  # Map condition indices back to fixed effects: use the maximum score across
  # the columns associated with each effect (see ?modelPrune's Details for how
  # a multi-column factor is handled).
  .map_fixed_effects_by_columns(
    X, model, engine_str, fixed_effects,
    score_fn = function(pred, matching_cols) {
      if (any(zero_var[matching_cols])) return(NA)
      if (is.null(condition_indices)) return(Inf)  # SVD failed on the non-constant columns

      col_indices <- which(colnames(X_use) %in% matching_cols)
      if (length(col_indices) > 0) {
        max(condition_indices[col_indices])
      } else {
        max(condition_indices)  # Fallback: use overall condition number
      }
    },
    on_missing = function(pred) NA
  )
}
