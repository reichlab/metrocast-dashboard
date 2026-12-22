#!/usr/bin/env Rscript
# Build the evaluation data for sample-evals.qmd from the flu-metrocast hub's sample forecasts.
#
# The stock hubverse evaluation pipeline (hubPredEvalsData) does not score sample output yet,
# and fails on this hub because it mixes last season's quantile output with this season's
# samples. This script scores the current season's sample round directly with hubEvals and
# writes data in the layout the predevals component reads:
#
#   <out>/predevals-options.json
#   <out>/scores/<length>/<target>/<eval set>/scores.csv        one row per model
#   <out>/scores/<length>/<target>/<eval set>/<by>/scores.csv   one row per model and <by> value
#
# The scores are joint (multivariate): the energy and variogram scores. Samples are joint across
# the weeks of a trajectory (the task ids outside the hub's compound_taskid_set), so each
# trajectory (one model, reference date, target and location) gets one score, computed on every
# week that has an observation so far. A trajectory with only one observed week has no joint
# structure to score, so it is left out. Scored trajectories are counted in `n`. Since a score
# covers a whole trajectory, scores can't be broken down by horizon.
# Every score is computed both on the natural scale and on a log scale (see LOG_OFFSET), each
# with its relative skill.
#
# Models are split by forecast length into short-term forecasters (no submission beyond
# SHORT_TERM_MAX_HORIZON) and long-term (full-season) forecasters. Two groups are scored: the
# short-term group has every model, with the long-term models' forecasts cut to horizons up to
# SHORT_TERM_MAX_HORIZON, and the long-term group has the long-term models' full forecasts.
# Within a group every model forecasts the same weeks, so their trajectories are scored on the
# same weeks and their scores are comparable. The page offers the lengths listed under
# `forecast_lengths` in predevals-options.json as its own menu (predevals ignores that field).
#
# Each group has its own baseline for relative skill (BASELINES): the short-term baseline only
# forecasts as far as the short-term models, so it is left out of the long-term group, which uses
# the seasonal baseline instead. A group (or target) whose baseline has no scores gets no relative
# skill.
#
# Usage (inside the ghcr.io/hubverse-org/hubpredevalsdata-docker image, which has hubEvals):
#   Rscript scripts/build_sample_evals.R --hub <hub path> --out <output dir>

suppressPackageStartupMessages({
  library(dplyr)
})

SHORT_TERM_MAX_HORIZON <- 3
# The baseline for relative skill in each group.
BASELINES <- c(
  "short-term" = "epiENGAGE-baseline",
  "long-term" = "epiENGAGE-baseline_seasonal"
)
# Same evaluation windows as predevals-config.yml: the whole season, and the last 5 rounds.
N_LAST_ROUNDS <- 5
METRICS <- c("energy_score", "variogram_score")
# Every score also gets a relative skill.
RELATIVE_METRICS <- METRICS
# Every score is also computed on a log scale, log(x + LOG_OFFSET), as hubPredEvalsData's
# `log_shift` transform does (the offset keeps zero observations and samples finite). Those
# scores go in `<metric>__<LOG_LABEL>` columns, which predevals shows as "<metric> (log)".
LOG_OFFSET <- 1
LOG_LABEL <- "log"
LOG_TRANSFORM <- list(
  fun = "log_shift",
  label = LOG_LABEL,
  append = TRUE,
  description = sprintf("Natural logarithm after adding an offset to the values (offset = %s).", LOG_OFFSET)
)
# Scores are for whole trajectories, so they can't be split by horizon.
DISAGGREGATE_BY <- c("location", "reference_date")
FORECAST_LENGTHS <- c(
  "short-term" = "Up to 4 weeks ahead",
  "long-term" = "Full season"
)
TASK_COLS <- c("reference_date", "target", "horizon", "target_end_date", "location")

parse_args <- function(args) {
  opts <- list(hub = NULL, out = "out")
  i <- 1
  while (i <= length(args)) {
    key <- sub("^--", "", args[[i]])
    if (!key %in% names(opts) || i == length(args)) {
      stop("Usage: build_sample_evals.R --hub <hub path> [--out <output dir>]")
    }
    opts[[key]] <- args[[i + 1]]
    i <- i + 2
  }
  if (is.null(opts$hub)) stop("--hub is required")
  opts
}

# The last round in tasks.json whose model tasks use the sample output type, with what we need
# from each of its model tasks.
sample_round_tasks <- function(hub) {
  tasks <- jsonlite::read_json(file.path(hub, "hub-config", "tasks.json"))
  has_sample <- vapply(
    tasks$rounds,
    function(r) any(vapply(r$model_tasks, function(mt) "sample" %in% names(mt$output_type), TRUE)),
    TRUE
  )
  if (!any(has_sample)) stop("No round in tasks.json uses the sample output type")
  round <- tasks$rounds[[max(which(has_sample))]]
  lapply(round$model_tasks, function(mt) {
    meta <- mt$target_metadata[[1]]
    list(
      target = meta$target_id,
      target_name = meta$target_name,
      target_units = meta$target_units,
      compound_taskid_set = unlist(mt$output_type$sample$output_type_id_params$compound_taskid_set),
      reference_dates = as.Date(unlist(c(
        mt$task_ids$reference_date$required,
        mt$task_ids$reference_date$optional
      )))
    )
  })
}

read_oracle <- function(hub, targets, season_start) {
  hubData::connect_target_oracle_output(hub) |>
    dplyr::collect() |>
    dplyr::mutate(target_end_date = as.Date(.data$target_end_date)) |>
    dplyr::filter(
      .data$target %in% targets,
      .data$target_end_date >= season_start - 7,
      !is.na(.data$oracle_value)
    ) |>
    dplyr::select("target_end_date", "location", "target", "oracle_value")
}

# Which group each model belongs to for each target, from the furthest horizon it has submitted.
model_groups <- function(hub_con, targets, season_start) {
  hub_con |>
    dplyr::filter(
      .data$output_type == "sample",
      .data$target %in% targets,
      .data$reference_date >= season_start
    ) |>
    dplyr::distinct(.data$model_id, .data$target, .data$reference_date, .data$target_end_date) |>
    dplyr::collect() |>
    dplyr::mutate(
      horizon = as.integer(as.Date(.data$target_end_date) - as.Date(.data$reference_date)) %/% 7
    ) |>
    dplyr::summarise(max_horizon = max(.data$horizon), .by = c("model_id", "target")) |>
    dplyr::mutate(
      group = ifelse(.data$max_horizon > SHORT_TERM_MAX_HORIZON, "long-term", "short-term")
    )
}

# Sample forecasts for the season, kept only where there is an observation to score against.
read_model_output <- function(hub_con, targets, season_start, oracle) {
  last_observed <- max(oracle$target_end_date)
  hub_con |>
    dplyr::filter(
      .data$output_type == "sample",
      .data$target %in% targets,
      .data$reference_date >= season_start,
      .data$target_end_date <= last_observed
    ) |>
    dplyr::collect() |>
    dplyr::mutate(
      reference_date = as.Date(.data$reference_date),
      target_end_date = as.Date(.data$target_end_date),
      output_type_id = as.character(.data$output_type_id),
      # round 2 has no horizon task id (the hub schema's column is NA), so derive it
      horizon = as.integer(.data$target_end_date - .data$reference_date) %/% 7
    ) |>
    dplyr::semi_join(oracle, by = c("target_end_date", "location", "target")) |>
    dplyr::select("model_id", dplyr::all_of(TASK_COLS), "output_type", "output_type_id", "value")
}

# Trajectories with at least two observed weeks: the forecasts that have joint structure to score.
multi_week_trajectories <- function(model_out, compound_taskid_set) {
  model_out |>
    dplyr::filter(
      dplyr::n_distinct(.data$target_end_date) >= 2,
      .by = c("model_id", dplyr::all_of(compound_taskid_set))
    )
}

# Keep some per-trajectory scores without losing the class and attributes that
# summarize_model_out_scores() needs.
subset_scores <- function(scores, keep) {
  out <- scores[keep, , drop = FALSE]
  for (a in c("metrics", "transform_append")) attr(out, a) <- attr(scores, a)
  class(out) <- class(scores)
  out
}

# Summaries of one group's scores in one evaluation set, disaggregated by `by` (or overall),
# with relative skill to `baseline` when it has scores to compare with. The count of scored
# forecasts goes in column `n`.
summarize <- function(scores, by, baseline = NULL) {
  if (!isTRUE(baseline %in% scores$model_id)) baseline <- NULL
  hubEvals::summarize_model_out_scores(
    scores,
    relative_metrics = if (!is.null(baseline)) intersect(RELATIVE_METRICS, attr(scores, "metrics")) else NULL,
    baseline = baseline,
    by = c("model_id", by),
    include_count = TRUE
  ) |>
    tibble::as_tibble() |>
    dplyr::rename(n = "count") |>
    dplyr::arrange(dplyr::across(dplyr::all_of(c("model_id", by))))
}

# Summaries on both scales, one row per model (and `by` value), the log-scale columns suffixed
# with "__<LOG_LABEL>".
summarize_both_scales <- function(natural, log_scale, by, baseline) {
  key <- c("model_id", by)
  logged <- summarize(log_scale, by, baseline) |> dplyr::select(-"n")
  metric_cols <- setdiff(names(logged), key)
  names(logged)[match(metric_cols, names(logged))] <- paste0(metric_cols, "__", LOG_LABEL)
  dplyr::left_join(summarize(natural, by, baseline), logged, by = key)
}

# Columns for `metrics`, each log-scale column right after its natural one (as hubPredEvalsData
# orders them).
with_log <- function(cols) as.vector(rbind(cols, paste0(cols, "__", LOG_LABEL)))
relative_cols <- function(metrics) with_log(paste0(metrics, "_scaled_relative_skill"))
# The metric menu lists each score before its relative skill, so the plot's default metric (the
# first) is one every view has, including those without a baseline.
score_metric_cols <- function() unlist(lapply(METRICS, function(m) c(with_log(m), relative_cols(m))))

# The table groups the columns by score, in hubPredEvalsData's order: relative skill, its log
# version, the score, its log version; then the count.
table_metric_cols <- function() unlist(lapply(METRICS, function(m) c(relative_cols(m), with_log(m))))

write_scores <- function(scores, by, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  cols <- c("model_id", by, table_metric_cols(), "n")
  # Every file has the same columns; blank where a score doesn't apply (relative skill without
  # a baseline).
  for (col in setdiff(cols, names(scores))) scores[[col]] <- NA_real_
  utils::write.csv(scores[, cols], path, row.names = FALSE, na = "")
}

main <- function() {
  opts <- parse_args(commandArgs(trailingOnly = TRUE))
  hub <- opts$hub
  out <- opts$out

  model_tasks <- sample_round_tasks(hub)
  targets <- vapply(model_tasks, `[[`, "", "target")
  season_start <- min(do.call(c, lapply(model_tasks, `[[`, "reference_dates")))
  message("Sample round starts ", season_start, "; targets: ", paste(targets, collapse = ", "))
  # Flu seasons run Aug 1 -> Jul 31; name the full-season evaluation set after this one.
  start_year <- as.integer(format(season_start, "%Y")) -
    (as.integer(format(season_start, "%m")) < 8)
  season_name <- sprintf("%d-%d season", start_year, start_year + 1)

  hub_con <- hubData::connect_hub(hub)
  oracle <- read_oracle(hub, targets, season_start)
  groups <- model_groups(hub_con, targets, season_start)
  model_out <- read_model_output(hub_con, targets, season_start, oracle)
  message(
    "Read ", nrow(model_out), " samples from ", dplyr::n_distinct(model_out$model_id),
    " models; observations through ", max(oracle$target_end_date)
  )

  unlink(file.path(out, c("scores", "predevals-options.json")), recursive = TRUE)
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  option_targets <- list()
  lengths_present <- character(0)

  for (mt in model_tasks) {
    mo <- dplyr::filter(model_out, .data$target == mt$target)
    if (nrow(mo) == 0) {
      message("No scoreable forecasts for ", mt$target, "; skipping")
      next
    }
    message("Scoring ", mt$target)
    # Unsummarized scores of `model_out` on the natural scale and the log scale.
    score_both_scales <- function(model_out, ...) {
      score <- function(...) hubEvals::score_model_out(model_out, oracle, summarize = FALSE, ...)
      list(
        natural = score(...),
        log = score(
          ...,
          transform = function(x) scoringutils::log_shift(x, offset = LOG_OFFSET),
          transform_label = LOG_LABEL
        )
      )
    }
    # Joint scores of the trajectories in `model_out`, or NULL if none has two observed weeks.
    score_joint <- function(model_out) {
      joint_mo <- multi_week_trajectories(model_out, mt$compound_taskid_set)
      if (nrow(joint_mo) == 0) return(NULL)
      score_both_scales(joint_mo, metrics = METRICS, compound_taskid_set = mt$compound_taskid_set)
    }
    # Each group's scores. The short-term group also has the long-term models, cut to the weeks
    # the short-term models forecast, so their trajectories are scored on the same weeks.
    group_scores <- list(
      "short-term" = score_joint(dplyr::filter(mo, .data$horizon <= SHORT_TERM_MAX_HORIZON)),
      "long-term" = score_joint(mo)
    )

    rounds <- sort(unique(mo$reference_date))
    eval_sets <- stats::setNames(
      list(rounds, utils::tail(rounds, N_LAST_ROUNDS)),
      c(season_name, "Last 4 weeks")
    )
    target_groups <- dplyr::filter(groups, .data$target == mt$target)

    for (group in names(FORECAST_LENGTHS)) {
      # every model forecasts the short-term weeks; only long-term models the rest of the season
      members <- target_groups$model_id[group == "short-term" | target_groups$group == group]
      s <- group_scores[[group]]
      if (length(members) == 0 || is.null(s)) next
      lengths_present <- union(lengths_present, group)

      for (eval_set in names(eval_sets)) {
        pick <- function(s) {
          subset_scores(s, s$model_id %in% members & s$reference_date %in% eval_sets[[eval_set]])
        }
        for (by in c(list(NULL), as.list(DISAGGREGATE_BY))) {
          # file.path() returns character(0) if any part is NULL
          path <- do.call(
            file.path,
            as.list(c(out, "scores", group, mt$target, eval_set, by, "scores.csv"))
          )
          summary <- summarize_both_scales(
            pick(s$natural), pick(s$log), by, baseline = BASELINES[[group]]
          )
          write_scores(summary, by, path)
        }
      }
    }

    if (all(vapply(group_scores, is.null, TRUE))) {
      message("No trajectories with two observed weeks for ", mt$target, "; skipping")
      next
    }
    option_targets[[length(option_targets) + 1]] <- list(
      target_id = mt$target,
      target_name = mt$target_name,
      target_units = mt$target_units,
      metrics = score_metric_cols(),
      relative_metrics = RELATIVE_METRICS,
      baseline = BASELINES[["short-term"]],
      disaggregate_by = DISAGGREGATE_BY,
      transform = LOG_TRANSFORM
    )
  }

  options <- list(
    targets = option_targets,
    forecast_lengths = lapply(
      intersect(names(FORECAST_LENGTHS), lengths_present),
      function(id) list(id = id, label = FORECAST_LENGTHS[[id]])
    ),
    eval_sets = list(
      list(eval_set_name = season_name, round_filters = list(min = as.character(season_start))),
      list(
        eval_set_name = "Last 4 weeks",
        round_filters = list(min = as.character(season_start), n_last = N_LAST_ROUNDS)
      )
    )
  )
  jsonlite::write_json(
    options, file.path(out, "predevals-options.json"),
    auto_unbox = TRUE, pretty = TRUE
  )
  message("Wrote ", length(list.files(out, recursive = TRUE)), " files to ", out)
}

main()
