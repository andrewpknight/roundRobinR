# =============================================================================
# cpsrm.R  —  Top-level entry point for the Co-Partner SRM
# =============================================================================
#
# cpsrm() is the one function most users need. It either builds the
# actor/partner dummy matrices itself (the default) or uses dummies the user
# supplies, then fits the model with cpsrm_run(). Rows with missing values are
# dropped AFTER the partner sets are defined from the complete data, so a
# group member with a missing outcome still counts as a partner of the others.
# =============================================================================

#' Fit the Co-Partner Social Relations Model
#'
#' \code{cpsrm()} is the main entry point for the Co-Partner SRM. Give it
#' long-format data and the names of the outcome, actor, and group columns;
#' it builds the actor/partner dummy matrices (see
#' \code{\link{create_cp_dummies}}) and fits the model with
#' \code{\link{cpsrm_run}}. Alternatively, supply your own dummy columns via
#' \code{actor_dummies} and \code{partner_dummies}; \code{cpsrm()} then uses
#' them as given. Either way, the call looks the same and every
#' \code{\link{cpsrm_run}} option is available through \code{...}.
#'
#' \strong{Missing values.} Rows with a missing value in \code{dv}, in any
#' \code{fixed_effects} column, or in \code{location_id} are dropped before
#' fitting. Partner sets are defined from \emph{all} rows of \code{data}
#' first, so a group member with a missing outcome still counts as a partner
#' of the other members; he or she is simply not an observation. (Filtering
#' rows yourself before calling \code{cpsrm()} would instead remove that
#' person from the others' partner sets.) Missing values in \code{actor_id}
#' or \code{group_id} are an error.
#'
#' \strong{Your own columns are never touched.} Internally generated dummy
#' columns use reserved names, so \code{data} may contain columns called
#' \code{A1}, \code{P1}, etc.
#'
#' \strong{Groups that differ from the partner sets.} \code{group_id} defines
#' both who the co-partners are and the team (group) random effect. To
#' index the group effect differently from the partner sets (for example,
#' re-indexing teams by their membership), build the dummies once with
#' \code{\link{create_cp_dummies}} from the original groups, add them to
#' \code{data}, and pass their column names via \code{actor_dummies} and
#' \code{partner_dummies} while setting \code{group_id} to the new index.
#'
#' @param data a \code{data.frame} in long format, one row per
#'   person-group observation
#' @param dv character; column name of the outcome variable
#' @param actor_id character; column name of the actor/person identifier
#' @param group_id character; column name of the group identifier
#' @param location_id character or \code{NULL}; column name of a
#'   higher-level clustering variable (e.g. course, site), if any
#' @param weight_partners logical; how partner dummies are scaled and how
#'   \eqn{\sigma_P^2} is interpreted. Applied when dummies are built, and
#'   passed to \code{\link{cpsrm_run}} either way. See
#'   \code{\link{create_cp_dummies}}. Default \code{TRUE}
#' @param actor_dummies,partner_dummies \code{NULL} (default; dummies are
#'   built internally) or character vectors of column names in \code{data}
#'   holding your own prebuilt actor and partner dummies. Supply both or
#'   neither.
#' @param group_sizes \code{NULL} or an integer vector (length
#'   \code{nrow(data)}) of group sizes. Used only with prebuilt dummies;
#'   see \code{\link{cpsrm_run}}.
#' @param ... additional arguments passed through to
#'   \code{\link{cpsrm_run}} (e.g. \code{zero_rho}, \code{zero_partner},
#'   \code{fixed_effects}, \code{method}, \code{optimizer}, \code{se_method},
#'   \code{start}, \code{verbose})
#'
#' @return an object of class \code{"cpsrm"}; see \code{\link{cpsrm_run}}
#'   for the full return value. When the dummies were built internally,
#'   the output of \code{\link{create_cp_dummies}} is attached as
#'   \code{$dummies}. The number of observations dropped for missing values
#'   is attached as \code{$n_dropped}.
#'
#' @seealso \code{\link{cpsrm_run}}, the lower-level fitting function;
#'   \code{\link{create_cp_dummies}}
#'
#' @export
#'
#' @examples
#' \donttest{
#' # cpsrm() expects one row per PERSON per GROUP, with every other group
#' # member treated as a simultaneous co-partner (e.g. one row per player
#' # per team, as in three-person golf teams). This example simulates a small,
#' # correctly-shaped dataset: 30 three-person teams drawn from a pool of 90
#' # players.
#' set.seed(1)
#' team_dat <- do.call(rbind, lapply(1:30, function(g) {
#'   data.frame(player = sample(1:90, 3), team = g)
#' }))
#' team_dat$score <- rnorm(nrow(team_dat), mean = 70, sd = 3)
#'
#' fit <- cpsrm(
#'   data         = team_dat,
#'   dv           = "score",
#'   actor_id     = "player",
#'   group_id     = "team",
#'   zero_rho     = TRUE,     # keep the toy example fast/well-behaved
#'   se_method    = "none",
#'   stage1_maxit = 100,
#'   stage2_maxit = 100
#' )
#' print(fit)
#' }
cpsrm <- function(data,
                  dv,
                  actor_id,
                  group_id,
                  location_id     = NULL,
                  weight_partners = TRUE,
                  actor_dummies   = NULL,
                  partner_dummies = NULL,
                  group_sizes     = NULL,
                  ...) {

  stopifnot(is.data.frame(data))
  data <- as.data.frame(data)

  fixed_effects <- list(...)$fixed_effects
  needed <- c(dv, actor_id, group_id, location_id, fixed_effects)
  absent <- setdiff(needed, names(data))
  if (length(absent) > 0)
    stop("Column(s) not found in data: ", paste(absent, collapse = ", "))
  if (anyNA(data[[actor_id]]) || anyNA(data[[group_id]]))
    stop("Missing values in '", actor_id, "' or '", group_id,
         "' are not allowed: every row must identify its actor and group.")
  if (xor(is.null(actor_dummies), is.null(partner_dummies)))
    stop("Supply both 'actor_dummies' and 'partner_dummies', or neither.")

  built <- is.null(actor_dummies)
  dummies <- NULL

  if (built) {
    # Build on ALL rows so partner sets reflect who was actually in each group.
    dummies <- create_cp_dummies(
      data            = data,
      actor_id        = actor_id,
      group_id        = group_id,
      weight_partners = weight_partners,
      prefix_actor    = ".cpsrm_A",
      prefix_partner  = ".cpsrm_P"
    )
    clash <- intersect(c(dummies$actor_names, dummies$partner_names), names(data))
    if (length(clash) > 0)
      stop("Reserved column names in 'data': ", paste(clash, collapse = ", "),
           ". Rename them.")
    data          <- cbind(data, dummies$actor_mat, dummies$partner_mat)
    actor_dummies   <- dummies$actor_names
    partner_dummies <- dummies$partner_names
    group_sizes     <- dummies$group_sizes
  } else {
    absent <- setdiff(c(actor_dummies, partner_dummies), names(data))
    if (length(absent) > 0)
      stop("Dummy column(s) not found in data: ", paste(absent, collapse = ", "))
    if (!is.null(group_sizes) && length(group_sizes) != nrow(data))
      stop("'group_sizes' must have length nrow(data).")
  }

  # Drop rows with missing analysis variables, after partner sets are defined.
  keep <- stats::complete.cases(data[, unique(c(dv, location_id, fixed_effects)),
                                     drop = FALSE])
  n_dropped <- sum(!keep)
  if (n_dropped > 0) {
    message(n_dropped, " of ", length(keep), " rows dropped for missing values in ",
            "the outcome, location, or fixed-effect columns. Partner sets were ",
            "defined from all rows.")
    data <- data[keep, , drop = FALSE]
    if (!is.null(group_sizes)) group_sizes <- group_sizes[keep]
  }

  fit <- cpsrm_run(
    dv              = dv,
    actor_id        = actor_id,
    group_id        = group_id,
    data            = data,
    actor_dummies   = actor_dummies,
    partner_dummies = partner_dummies,
    group_sizes     = group_sizes,
    location_id     = location_id,
    weight_partners = weight_partners,
    ...
  )

  fit$dummies   <- dummies
  fit$n_dropped <- n_dropped
  fit
}
