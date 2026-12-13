#' Compare two independent groups with SAM
#'
#' Store scores, q-values, calls and exclusions in `sam` and the permutation
#' FDR grid in `sam_thresholds`. Use [step_filter_calls()] to choose a
#' fitted delta or apply a feature-level q-value cutoff.
#' @inheritParams glystats::gly_sam
#' @template step-route
#' @examples
#' blueprint(step_dea_sam(delta = 1) |> step_filter_calls())
#' @export
step_dea_sam <- function(
  .upstream = NULL,
  ...,
  group_col = "group",
  ref_group = NULL,
  delta = NULL,
  n_perm = 100L,
  s0 = NULL,
  seed = 1L,
  add_info = TRUE,
  log_transform = NULL
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  .permutation_step(
    .upstream,
    "sam",
    .step_signature(match.call()),
    list(
      group_col = group_col,
      ref_group = ref_group,
      delta = delta,
      n_perm = n_perm,
      s0 = s0,
      seed = seed,
      add_info = add_info,
      log_transform = log_transform
    )
  )
}

#' Compare two independent groups with EBAM
#'
#' Store score tails, posterior probabilities, local FDR and exclusions in
#' `ebam`. The `ebam_thresholds` table reports permutation FDR for each
#' fitted posterior threshold. Connect [step_filter_calls()] to retain calls.
#' @inheritParams glystats::gly_ebam
#' @template step-route
#' @examples
#' blueprint(step_dea_ebam(posterior_threshold = 0.9) |> step_filter_calls())
#' @export
step_dea_ebam <- function(
  .upstream = NULL,
  ...,
  group_col = "group",
  ref_group = NULL,
  posterior_threshold = 0.9,
  n_perm = 100L,
  a0 = NULL,
  seed = 1L,
  add_info = TRUE,
  log_transform = NULL
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  .permutation_step(
    .upstream,
    "ebam",
    .step_signature(match.call()),
    list(
      group_col = group_col,
      ref_group = ref_group,
      posterior_threshold = posterior_threshold,
      n_perm = n_perm,
      a0 = a0,
      seed = seed,
      add_info = add_info,
      log_transform = log_transform
    )
  )
}

.permutation_step <- function(.upstream, method, signature, args) {
  step(
    .upstream = .upstream,
    id = paste0("dea_", method),
    label = paste("Two-group", toupper(method)),
    signature = signature,
    connected = .model_port(method, args$group_col),
    packages = c("glystats", "siggenes"),
    run = function(ctx) {
      fun <- switch(method, sam = glystats::gly_sam, ebam = glystats::gly_ebam)
      fit <- rlang::exec(fun, ctx$data$exp, !!!args)
      ctx |>
        ctx_add_data("dea_res", fit) |>
        ctx_add_table(
          method,
          glystats::get_tidy_result(fit),
          "Feature scores, calls and reasons for exclusion."
        ) |>
        ctx_add_table(
          paste0(method, "_thresholds"),
          fit$thresholds,
          "Score cutoffs and permutation FDR by threshold."
        )
    },
    report = function(x) {
      fit <- x$data$dea_res
      sprintf(
        "%s tested %d of %d features and evaluated %d thresholds.",
        toupper(method),
        sum(is.na(fit$tidy_result$exclusion)),
        nrow(x$exp),
        nrow(fit$thresholds)
      )
    }
  )
}

#' Retain features called by SAM or EBAM
#'
#' With one fitted threshold, use the backend calls. With several thresholds,
#' select one from the fitted grid. EBAM calls use its inclusive score tails.
#' Returns an experiment in the original row order.
#' @param threshold A fitted SAM delta or EBAM posterior threshold.
#' @param q_cutoff For SAM only, select by maximum feature q-value instead of
#'   using a delta. Cannot be combined with `threshold`.
#' @template step-route
#' @examples
#' blueprint(step_dea_sam(delta = c(0.5, 1)) |> step_filter_calls(threshold = 1))
#' @export
step_filter_calls <- function(
  .upstream = NULL,
  ...,
  threshold = NULL,
  q_cutoff = NULL
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  checkmate::assert_number(threshold, finite = TRUE, null.ok = TRUE)
  checkmate::assert_number(q_cutoff, lower = 0, upper = 1, null.ok = TRUE)
  if (!is.null(threshold) && !is.null(q_cutoff)) {
    cli::cli_abort("Supply only one of {.arg threshold} and {.arg q_cutoff}.")
  }
  step(
    .upstream = .upstream,
    id = "filter_calls",
    label = "Filter permutation test calls",
    connected = .fit_port(
      "exp",
      "selected",
      if (is.null(q_cutoff)) c("sam", "ebam") else "sam"
    ),
    signature = .step_signature(match.call()),
    run = function(ctx) {
      fit <- ctx$data$dea_res
      tbl <- fit$tidy_result
      grid <- fit$thresholds
      if (!is.null(q_cutoff)) {
        keep <- tbl$q_value <= q_cutoff
      } else if (is.null(threshold)) {
        if (nrow(grid) != 1L) {
          cli::cli_abort("Select a fitted {.arg threshold} from the grid.")
        }
        keep <- tbl$called
      } else {
        sam <- inherits(fit, "glystats_sam_res")
        values <- if (sam) grid$delta else grid$posterior_threshold
        i <- match(threshold, values)
        if (is.na(i)) {
          cli::cli_abort("The selected {.arg threshold} was not fitted.")
        }
        score <- if (sam) tbl$d else tbl$z
        keep <- score <= grid$cutoff_lower[i] | score >= grid$cutoff_upper[i]
      }
      ctx_add_data(
        ctx,
        "selected",
        ctx$data$exp[which(keep & is.na(tbl$exclusion)), ]
      )
    }
  )
}
