# Helpers for the Shiny app's C-PASS tab (see inst/shiny/server_app.R).

.cpass_to_date <- function(x) {
  if (inherits(x, "Date")) return(x)
  if (inherits(x, "POSIXt")) {
    tz <- attr(x, "tzone")
    tz <- if (is.null(tz) || !length(tz)) "" else tz[[1L]]
    return(as.Date(x, tz = tz))
  }
  as.Date(x)
}

#' Assign each (id, date) row to at most one nearest menses onset window.
#'
#' Defaults (`days_before = 7`, `days_after = 9`) align with C-PASS cycle day
#' bounds `-7..-1` and `1..10` (`day 1` = onset date), avoiding dead boundary
#' days and preventing overlapping windows from duplicating rows on join.
add_cpass_count <- function(data, days_before = 7, days_after = 9) {
  `%>%` <- magrittr::`%>%`

  data_clean <- data %>%
    dplyr::select(-dplyr::any_of("cpass_count"))

  data_ungrouped <- dplyr::ungroup(data_clean)

  # Step 1: Identify each unique menses onset date per participant.
  menses_rows <- data_ungrouped %>%
    dplyr::mutate(.date_std = .cpass_to_date(.data$date)) %>%
    dplyr::group_by(.data$id, .data$.date_std) %>%
    dplyr::summarise(
      .is_onset = any(!is.na(.data$menses) & .data$menses == 1),
      .groups = "drop"
    ) %>%
    dplyr::arrange(.data$id, .data$.date_std) %>%
    dplyr::group_by(.data$id) %>%
    dplyr::mutate(menses_index = cumsum(.data$.is_onset)) %>%
    dplyr::filter(.data$.is_onset) %>%
    dplyr::ungroup() %>%
    dplyr::select("id", "menses_index", menses_date = ".date_std")

  if (nrow(menses_rows) == 0L) {
    return(dplyr::mutate(data_clean, cpass_count = NA_integer_))
  }

  # Step 2: Assign each unique (id, date) to its single nearest onset window.
  # Ties break toward the earlier onset (`menses_index` ascending).
  cpass_labeled <- data_ungrouped %>%
    dplyr::mutate(.date_std = .cpass_to_date(.data$date)) %>%
    dplyr::distinct(.data$id, .data$date, .data$.date_std) %>%
    dplyr::inner_join(menses_rows, by = "id", relationship = "many-to-many") %>%
    dplyr::mutate(
      .diff_days = as.numeric(.data$.date_std - .data$menses_date)
    ) %>%
    dplyr::filter(
      !is.na(.data$.diff_days),
      .data$.diff_days >= -days_before,
      .data$.diff_days <= days_after
    ) %>%
    dplyr::mutate(.abs_dist = abs(.data$.diff_days)) %>%
    dplyr::group_by(.data$id, .data$date) %>%
    dplyr::arrange(.data$.abs_dist, .data$menses_index, .by_group = TRUE) %>%
    dplyr::slice(1) %>%
    dplyr::ungroup() %>%
    dplyr::select("id", "date", cpass_count = "menses_index")

  # Step 3: Join back to full data (at most one label row per (id, date)).
  dplyr::left_join(data_clean, cpass_labeled, by = c("id", "date"))
}

#' Compute C-PASS cycle day from calendar offset to the nearest menses onset.
#'
#' Day 1 is the menses onset date (`-7..-1` premenstrual, `1..10` postmenstrual
#' for defaults `days_before = 7`, `days_after = 9`). Because day is derived
#' from `date - onset_date` rather than row index, duplicate or missing rows
#' never shift day codes.
cycleCount <- function(menses, date, days_before = 7, days_after = 9) {
  d <- .cpass_to_date(date)
  onset_dates <- sort(unique(d[!is.na(menses) & menses == 1]))
  if (!length(onset_dates)) {
    return(rep(NA_real_, length(menses)))
  }

  diff_mat <- outer(as.numeric(d), as.numeric(onset_dates), "-")
  in_win <- !is.na(diff_mat) & diff_mat >= -days_before & diff_mat <= days_after

  day_mat <- ifelse(diff_mat >= 0, diff_mat + 1, diff_mat)
  day_mat[!in_win] <- NA_real_

  dist_mat <- ifelse(in_win, abs(diff_mat), Inf)
  best_idx <- max.col(-dist_mat, ties.method = "first")
  has_any <- rowSums(in_win) > 0L

  out <- rep(NA_real_, length(d))
  if (any(has_any)) {
    out[has_any] <- day_mat[cbind(which(has_any), best_idx[has_any])]
  }
  out
}
