# Kaiaulu - https://github.com/sailuh/kaiaulu
#
# This Source Code Form is subject to the terms of the Mozilla Public
# License, v. 2.0. If a copy of the MPL was not distributed with this
# file, You can obtain one at https://mozilla.org/MPL/2.0/.

# metric_function <- metric_churn_per_commit_interval

#' Calculate Metric for Commit Interval
#'
#' Calculates a metric using `metric_function` for a list of commit intervals specified in `dt_range`. All commit
#' ranges must exist in `project_git` in order to derive the original timestamps to subset the interval.
#' @param project_git a data.table where the key is commit+file
#' @param dt_range a data.table which contains a column `range` specifying the
#' commit interval on the form `commitsha1-commitsha2`
#' @param metric_function A metric function from metric.R to apply to each interval
#' @param file_extensions a character vector of extensions (e.g. c(py,java)) to *keep*
#' @param substring_filepath a character vector of substrings (e.g. c(py,java)) we wish to *filter*
#' @param file_column_name a string indicating the column name which contains filepaths
#' @return a numeric vector of `metric_function` values for each commit interval specified in `dt_range`
#' @seealso \code{\link{metric_churn_per_commit_interval}} as an example of metric_function
#' @export
interval_commit_metric <- function(project_git,dt_range,metric_function,
                                   file_extensions,substring_filepath,file_column_name){
  commit_interval_metric <- c()
  for(i in 1:nrow(dt_range)){
    start_commit <- stri_split_regex(dt_range[i]$range,pattern = "-")[[1]][1]
    end_commit <- stri_split_regex(dt_range[i]$range,pattern = "-")[[1]][2]

    sum_metric <- filter_by_commit_interval(project_git,start_commit,end_commit)  %>%
      filter_by_file_extension(file_extensions,file_column_name)  %>%
      filter_by_filepath_substring(substring_filepath,file_column_name)  %>%
      metric_function()

    commit_interval_metric <- c(commit_interval_metric,sum_metric)
  }
  return(commit_interval_metric)
}
#' Get datetime from commit hash in a git log
#'
#' Locates the commit hash in `git_log` and obtains the timestamp. Assumes `git_log` contains a `data.AuthorDate``
#' column.
#' @param git_log a data.table where the key is commit+file
#' @param p_commit_hash a string character with the commit hash we want to obtain the datetime from
#' commit interval on the form `commitsha1-commitsha2`
#' @return a numeric vector of `metric_function` values for each commit interval specified in `dt_range`
#' @export
get_date_from_commit_hash <- function(git_log,p_commit_hash){
  #data.commit <- NULL # due to NSE notes in R CMD check
  return(git_log[commit_hash == p_commit_hash]$author_datetimetz[1])
}

#' Create Analysis Time Windows
#'
#' @description Splits the analysis period into consecutive, non-overlapping windows
#' of `size_days` days. The period and window size are specified under `analysis: window:`
#' in the project configuration file (see \code{\link{get_window_size}}), so every metric
#' computed with these windows can be joined on `start_datetime` and `end_datetime`.
#' This is the same windowing used in `social_smell_showcase.Rmd`.
#'
#' A window includes its `start_datetime` and excludes its `end_datetime`. If the
#' analysis period is not a multiple of `size_days`, the last incomplete window is
#' discarded, so no metric is calculated over a smaller interval.
#' @param start_datetime a POSIXct with the start of the analysis period. When the
#' configuration file specifies `start_commit`, use \code{\link{get_date_from_commit_hash}}.
#' @param end_datetime a POSIXct with the end of the analysis period. When the
#' configuration file specifies `end_commit`, use \code{\link{get_date_from_commit_hash}}.
#' @param size_days the number of days of each window (see \code{\link{get_window_size}})
#' @return a data table with one row per window and the columns start_datetime | end_datetime, in UTC
#' @export
#' @seealso \code{\link{get_window_size}}, \code{\link{get_window_start_commit}},
#' \code{\link{get_window_end_commit}}
create_time_windows <- function(start_datetime, end_datetime, size_days){
  if (!inherits(start_datetime, "POSIXct") || !inherits(end_datetime, "POSIXct")) {
    stop("start_datetime and end_datetime must be POSIXct.")
  }
  if (length(start_datetime) != 1 || length(end_datetime) != 1 ||
      is.na(start_datetime) || is.na(end_datetime)) {
    stop("start_datetime and end_datetime must each be a single datetime.")
  }
  if (!is.numeric(size_days) || length(size_days) != 1 || is.na(size_days) || size_days <= 0) {
    stop("size_days must be a single positive number of days.")
  }
  if (start_datetime >= end_datetime) {
    stop("start_datetime must be before end_datetime.")
  }
  # Show every window in UTC (this does not change the instant in time)
  attr(start_datetime, "tzone") <- "UTC"
  attr(end_datetime, "tzone") <- "UTC"

  boundaries <- seq.POSIXt(from = start_datetime, to = end_datetime,
                           by = stringi::stri_c(size_days, " day"))
  n_boundaries <- length(boundaries)
  if (n_boundaries < 2) {
    warning("The analysis period is shorter than one window of ", size_days,
            " days, so no window was created.")
    return(data.table::data.table(start_datetime = start_datetime[0],
                                  end_datetime = end_datetime[0]))
  }
  time_windows <- data.table::data.table(start_datetime = boundaries[-n_boundaries],
                                         end_datetime = boundaries[-1])
  return(time_windows)
}
#' @importFrom magrittr %>%
#' @importFrom data.table data.table
#' @importFrom data.table is.data.table
#' @importFrom data.table as.data.table
#' @importFrom data.table :=
#' @importFrom data.table rbindlist
#' @importFrom data.table setkey
#' @importFrom data.table setkeyv
#' @importFrom data.table setnames
NULL
