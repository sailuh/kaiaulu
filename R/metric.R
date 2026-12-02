# Kaiaulu - https://github.com/sailuh/kaiaulu
#
# This Source Code Form is subject to the terms of the Mozilla Public
# License, v. 2.0. If a copy of the MPL was not distributed with this
# file, You can obtain one at https://mozilla.org/MPL/2.0/.

#' File Bug Frequency
#'
#' The total number of commits of all closed bug type issues the file was involved.
#'
#' @param project_git a parsed git log obtained from \code{\link{parse_commit_message_id}}
#' @param jira_issues a parsed jira issue log obtained from \code{\link{parse_jira}}
#' @return a two column data.table of the form file_pathname | file_bug_frequency
#' @export
#' @family metrics
metric_file_bug_frequency <- function(project_git,jira_issues){

  jira_issues_bug <- jira_issues[(issue_status == "Closed" | issue_status == "Resolved") & issue_type == "Bug"][,.(issue_key,issue_type)]
  file_bug_frequency <- merge(project_git[,.(file_pathname,commit_message_id)],
                              jira_issues_bug,all.x=TRUE,by.x="commit_message_id",
                              by.y="issue_key")
  file_bug_frequency <- file_bug_frequency[!is.na(issue_type)]
  file_bug_frequency <- file_bug_frequency[,.(file_bug_frequency=.N),by = "file_pathname"]
  return(file_bug_frequency[,.(file_pathname,file_bug_frequency)])

}

#' File Non Bug Frequency
#'
#' The total number of commits of all closed non-bug type issues the file was involved.
#'
#' @param project_git a parsed git log obtained from \code{\link{parse_commit_message_id}}
#' @param jira_issues a parsed jira issue log obtained from \code{\link{parse_jira}}
#' @return a two column data.table of the form file_pathname | non_file_bug_frequency
#' @export
#' @family metrics
metric_file_non_bug_frequency <- function(project_git,jira_issues){

  jira_issues_non_bug <- jira_issues[(issue_status == "Closed" | issue_status == "Resolved") & issue_type != "Bug"][,.(issue_key,issue_type)]
  file_non_bug_frequency <- merge(project_git[,.(file_pathname,commit_message_id)],
                                  jira_issues_non_bug,all.x=TRUE,by.x="commit_message_id",
                              by.y="issue_key")
  file_non_bug_frequency <- file_non_bug_frequency[!is.na(issue_type)]
  file_non_bug_frequency <- file_non_bug_frequency[,.(file_non_bug_frequency=.N),by = "file_pathname"]
  return(file_non_bug_frequency[,.(file_pathname,file_non_bug_frequency)])

}

#' File Bug Churn
#'
#' The total churn sum of commits of all closed bug type issues the file was involved.
#'
#' @param project_git a parsed git log obtained from \code{\link{parse_commit_message_id}}
#' @param jira_issues a parsed jira issue log obtained from \code{\link{parse_jira}}
#' @return a two column data.table of the form file_pathname | file_bug_churn
#' @export
#' @family metrics
metric_file_bug_churn <- function(project_git,jira_issues){

  project_git <- metric_churn_per_commit_per_file(project_git)
  jira_issues_bug <- jira_issues[(issue_status == "Closed" | issue_status == "Resolved") & issue_type == "Bug"][,.(issue_key,issue_type)]
  file_bug_churn <- merge(project_git[,.(file_pathname,churn,commit_message_id)],
                              jira_issues_bug,all.x=TRUE,by.x="commit_message_id",
                              by.y="issue_key")
  file_bug_churn <- file_bug_churn[!is.na(issue_type)]
  file_bug_churn <- file_bug_churn[,.(file_bug_churn=sum(churn,na.rm=TRUE)),by = "file_pathname"]
  return(file_bug_churn[,.(file_pathname,file_bug_churn)])

}

#' File Non Bug Churn
#'
#' The total churn sum of commits of all closed non-bug type issues the file was involved.
#'
#' @param project_git a parsed git log obtained from \code{\link{parse_commit_message_id}}
#' @param jira_issues a parsed jira issue log obtained from \code{\link{parse_jira}}
#' @return a two column data.table of the form file_pathname | file_non_bug_churn
#' @export
#' @family metrics
metric_file_non_bug_churn <- function(project_git,jira_issues){

  project_git <- metric_churn_per_commit_per_file(project_git)
  jira_issues_non_bug <- jira_issues[(issue_status == "Closed" | issue_status == "Resolved") & issue_type != "Bug"][,.(issue_key,issue_type)]
  file_non_bug_churn <- merge(project_git[,.(file_pathname,churn,commit_message_id)],
                          jira_issues_non_bug,all.x=TRUE,by.x="commit_message_id",
                          by.y="issue_key")
  file_non_bug_churn <- file_non_bug_churn[!is.na(issue_type)]
  file_non_bug_churn <- file_non_bug_churn[,.(file_non_bug_churn=sum(churn,na.rm=TRUE)),by = "file_pathname"]
  return(file_non_bug_churn[,.(file_pathname,file_non_bug_churn)])

}

#' File Churn
#'
#' The total churn of a file
#'
#' @param project_git a parsed git log obtained from \code{\link{parse_gitlog}}
#' @return a two column data.table of the form file_pathname | file_churn
#' @export
#' @family metrics
metric_file_churn <- function(project_git){

  project_file_churn <- metric_churn_per_commit_per_file(project_git)
  project_file_churn <- project_file_churn[,.(file_churn=sum(churn)),by="file_pathname"]
  return(project_file_churn[,.(file_pathname,file_churn)])

}

#' Churn Metric
#'
#' Simply adds two columns, expected to be additions and deletions from a file.
#'
#' @param lines_added numeric vector additions to a file due to a commit
#' @param lines_removed numeric vector of deletions to a file due to a commit
#' in the table
#' @return a numeric vector of churn
#' @export
#' @family metrics
#' @seealso \code{\link{parse_gitlog}} to obtain additions and deletions from gitlog
metric_churn <- function(lines_added,lines_removed){
    churn <- lines_added + lines_removed
  return(churn)
}
# git_log is a data.table, where each row is identified by a commit. It must contain
# 4 columns in any order but with these column names: commit_hash, date, added, removed.

#' Churn Metric per Commit Interval
#'
#' Calculates the churn metric for a sequence of commits
#'
#' @param git_log a parsed git log table where each row is identified by commit+file
#' @return a single value with the sum of all churn in the commit interval
#' @family metrics
#' @seealso \code{\link{parse_gitlog}} to obtain `git_log``
#' @export
metric_churn_per_commit_interval <- function(git_log){
  churn <- NULL # due to NSE notes in R CMD check
  git_log <- metric_churn_per_commit_per_file(git_log)

  # Calculate Churn per Commit
  git_log <- git_log[,.(commit_churn=sum(churn)),by=c("commit_hash","author_datetimetz")]

  # Calculate the sum churn of the time interval
  commit_interval_churn <- sum(git_log$commit_churn)
  return(commit_interval_churn)
}
#' Churn Metric per Commit per File
#'
#' Calculates the churn metric for a sequence of commits per commit per file
#'
#' @param git_log a parsed git log table where each row is identified by commit+file
#' @return `git_log` with an additional `churn` column.
#' @family metrics
#' @seealso \code{\link{parse_gitlog}} to obtain `git_log`
#' @export
metric_churn_per_commit_per_file <- function(git_log){
  added <- removed <- NULL # due to NSE notes in R CMD check
  # Filter files which do not contain added or removed lines specified (i.e. value is "-")
  git_log <- git_log[lines_added != "-" & lines_removed != "-"]

  # Calculate Churn per Commit per File
  git_log$churn <- metric_churn(as.numeric(git_log$lines_added),
                                as.numeric(git_log$lines_removed))
  return(git_log)
}
#' Commit Message Id Coverage Metric
#'
#' Calculates the number of commits from the git log which contains the message id.
#'
#' @param git_log a parsed git log table where each row is identified by commit+file
#' @param commit_message_id_regex the regex to extract the id from the commit message
#' in the table
#' @return a single numeric value with the number of commits which contains the id
#' @export
#' @family metrics
#' @seealso \code{\link{parse_gitlog}} to obtain additions and deletions from gitlog
commit_message_id_coverage <- function(git_log,commit_message_id_regex){
  #data.commit <- data.message <- NULL
  git_log <- unique(git_log[,.(commit_hash,commit_message)])
  is_match <- stringi::stri_detect_regex(git_log$commit_message,
                                         pattern = commit_message_id_regex)
  return(length(is_match[is_match]))
}

#' Engagement Communication Metric
#'
#' @description Counts how many messages each author sent in each time window of
#' `time_windows` (see \code{\link{create_time_windows}}). Every author with at least
#' one message in the analysis period gets one row per window, so the output of all
#' engagement and productivity metrics share the same windows. A window in which an
#' author sent no message has a `message_count` of 0.
#' @param timestamp a POSIXct vector with the time of each message
#' @param author_login a vector with the author of each message
#' @param time_windows a data table with the columns `start_datetime` and `end_datetime`,
#' obtained from \code{\link{create_time_windows}}. A message belongs to a window if
#' start_datetime <= timestamp < end_datetime.
#' @return a data table with the columns author_login | start_datetime | end_datetime | message_count
#' @export
#' @family metrics
#' @seealso \code{\link{create_time_windows}} to create `time_windows` from the project configuration file
#' @references Wouter Mulder (2025). Am I finished yet? A discovery of burnout and
#' ragequits within open-source projects. (Master thesis, Jheronimus Academy of Data Science).
engagement_communication <- function(timestamp, author_login, time_windows) {
  window_id <- message_count <- NULL # due to NSE notes in R CMD check

  dt <- data.table::data.table(
    author_login = author_login,
    window_id = time_window_id(timestamp, time_windows)
  )
  dt <- dt[!is.na(window_id)]

  result <- dt[, .(message_count = .N), by = .(author_login, window_id)]
  result <- expand_author_time_windows(result, "author_login", time_windows)
  result[is.na(message_count), message_count := 0L]

  return(result[])
}

#' Engagement Sentiment Metric
#'
#' @description Applies an aggregate function to the sentiment (polarity) of each
#' author's messages in each time window of `time_windows`
#' (see \code{\link{create_time_windows}}). Every author with at least one message in
#' the analysis period gets one row per window. A window in which an author sent no
#' message (or only messages without a label) has an `aggregate_polarity` of NA.
#'
#' The polarity labels must be the strings "negative", "neutral" or "positive".
#' They are converted to -1, 0 and +1 before aggregation. Any other value,
#' including the legacy integer encoding (0, 1, 2), stops with an error instead of
#' being silently counted as neutral.
#' @param datetimetz A POSIXct vector with the time of each message
#' @param user_name_email A vector with the author of each message
#' @param polarity A character vector with the sentiment label of each message:
#' "negative", "neutral" or "positive". NA values are ignored by the aggregation.
#' @param time_windows a data table with the columns `start_datetime` and `end_datetime`,
#' obtained from \code{\link{create_time_windows}}. A message belongs to a window if
#' start_datetime <= datetimetz < end_datetime.
#' @param aggregate_func The aggregate function to apply to the polarity values in the windows.
#' The default is mean, but it can be overridden. It must accept `na.rm`.
#' @return A data table with the columns user_name_email | start_datetime | end_datetime | aggregate_polarity
#' @export
#' @family metrics
#' @seealso \code{\link{create_time_windows}} to create `time_windows` from the project configuration file
#' @references Wouter Mulder (2025). Am I finished yet? A discovery of burnout and
#' ragequits within open-source projects. (Master thesis, Jheronimus Academy of Data Science).
engagement_sentiment <- function(datetimetz, user_name_email, polarity, time_windows, aggregate_func = mean) {
  window_id <- aggregate_polarity <- NULL # due to NSE notes in R CMD check

  # Labels are stored as strings. Numbers are only generated here, on the fly.
  check_sentiment_labels(polarity)

  # Convert polarity strings to numeric representation: positive = 1, negative = -1, neutral = 0
  numeric_polarity <- data.table::fcase(polarity == "positive", 1,
                                        polarity == "negative", -1,
                                        polarity == "neutral", 0)

  dt <- data.table::data.table(
    user_name_email = user_name_email,
    window_id = time_window_id(datetimetz, time_windows),
    polarity = numeric_polarity
  )
  dt <- dt[!is.na(window_id)]

  result <- dt[, .(aggregate_polarity = if (all(is.na(polarity))) NA_real_
                   else as.numeric(aggregate_func(polarity, na.rm = TRUE))),
               by = .(user_name_email, window_id)]
  result <- expand_author_time_windows(result, "user_name_email", time_windows)

  return(result[])
}

#' Engagement Sentiment Share Metric
#'
#' @description Computes, for the whole project, the share of positive and of
#' negative messages in each time window of `time_windows`
#' (see \code{\link{create_time_windows}}). This is the one-hot encoding of the
#' labels (is_positive, is_neutral, is_negative) averaged per window. The neutral
#' share is left out because the three shares add up to 1.
#'
#' Every window gets one row. A window with no labeled message has a
#' `message_count` of 0 and NA shares.
#' @param datetimetz A POSIXct vector with the time of each message
#' @param polarity A character vector with the sentiment label of each message:
#' "negative", "neutral" or "positive". Messages with an NA label are not counted.
#' @param time_windows a data table with the columns `start_datetime` and `end_datetime`,
#' obtained from \code{\link{create_time_windows}}. A message belongs to a window if
#' start_datetime <= datetimetz < end_datetime.
#' @return A data table with the columns start_datetime | end_datetime | message_count | share_positive | share_negative
#' @export
#' @family metrics
#' @seealso \code{\link{engagement_sentiment}} for the average sentiment per author
engagement_sentiment_share <- function(datetimetz, polarity, time_windows) {
  window_id <- message_count <- NULL # due to NSE notes in R CMD check

  check_sentiment_labels(polarity)

  dt <- data.table::data.table(
    window_id = time_window_id(datetimetz, time_windows),
    polarity = polarity
  )
  dt <- dt[!is.na(window_id) & !is.na(polarity)]

  window_shares <- dt[, .(message_count = .N,
                          share_positive = mean(polarity == "positive"),
                          share_negative = mean(polarity == "negative")),
                      by = window_id]

  result <- data.table::data.table(window_id = seq_len(nrow(time_windows)),
                                   start_datetime = time_windows$start_datetime,
                                   end_datetime = time_windows$end_datetime)
  result <- merge(result, window_shares, by = "window_id", all.x = TRUE, sort = TRUE)
  result[is.na(message_count), message_count := 0L]
  result[, window_id := NULL]

  return(result[])
}

#' Productivity Author Commits Metric
#'
#' @description Counts the unique number of commits per author in each time window
#' of `time_windows` (see \code{\link{create_time_windows}}), based on a project's git log.
#' Every author with at least one commit in the analysis period gets one row per window.
#' A window in which an author made no commit has an `author_total_commits` of 0.
#' @param project_git a parsed git log obtained from \code{\link{parse_gitlog}}, with
#' `author_datetimetz` as POSIXct
#' @param time_windows a data table with the columns `start_datetime` and `end_datetime`,
#' obtained from \code{\link{create_time_windows}}. A commit belongs to a window if
#' start_datetime <= author_datetimetz < end_datetime.
#' @return a data table with the columns author_name_email | start_datetime | end_datetime | author_total_commits
#' @export
#' @family metrics
#' @seealso \code{\link{parse_gitlog}}, \code{\link{create_time_windows}}
productivity_author_commits <- function(project_git, time_windows) {
  author_name_email <- author_datetimetz <- commit_hash <- window_id <- author_total_commits <- NULL # due to NSE notes in R CMD check

  dt <- data.table::as.data.table(project_git)[, .(author_name_email, author_datetimetz, commit_hash)]
  dt[, window_id := time_window_id(author_datetimetz, time_windows)]
  dt <- dt[!is.na(window_id)]

  result <- dt[, .(author_total_commits = data.table::uniqueN(commit_hash)),
               by = .(author_name_email, window_id)]
  result <- expand_author_time_windows(result, "author_name_email", time_windows)
  result[is.na(author_total_commits), author_total_commits := 0L]

  return(result[])
}

#' Productivity Author Churn Metric
#'
#' @description Calculates the lines added, lines removed and churn per author in each
#' time window of `time_windows` (see \code{\link{create_time_windows}}), based on a
#' project's git log. Every author with at least one commit in the analysis period gets
#' one row per window. A window in which an author made no commit has 0 in all three columns.
#' @param project_git a parsed git log obtained from \code{\link{parse_gitlog}}, with
#' `author_datetimetz` as POSIXct
#' @param time_windows a data table with the columns `start_datetime` and `end_datetime`,
#' obtained from \code{\link{create_time_windows}}. A commit belongs to a window if
#' start_datetime <= author_datetimetz < end_datetime.
#' @return a data table with the columns author_name_email | start_datetime | end_datetime |
#' lines_added | lines_removed | author_churn
#' @export
#' @family metrics
#' @seealso \code{\link{parse_gitlog}}, \code{\link{create_time_windows}}
productivity_author_churn <- function(project_git, time_windows) {
  author_name_email <- author_datetimetz <- lines_added <- lines_removed <- churn <- NULL # due to NSE notes in R CMD check
  window_id <- author_churn <- NULL # due to NSE notes in R CMD check

  # Add churn per commit per file row (and filter out "-" rows)
  dt <- metric_churn_per_commit_per_file(data.table::as.data.table(project_git))
  dt[, window_id := time_window_id(author_datetimetz, time_windows)]
  dt <- dt[!is.na(window_id)]

  result <- dt[, .(lines_added = sum(as.numeric(lines_added), na.rm = TRUE),
                   lines_removed = sum(as.numeric(lines_removed), na.rm = TRUE),
                   author_churn = sum(churn, na.rm = TRUE)),
               by = .(author_name_email, window_id)]
  result <- expand_author_time_windows(result, "author_name_email", time_windows)
  result[is.na(lines_added), lines_added := 0]
  result[is.na(lines_removed), lines_removed := 0]
  result[is.na(author_churn), author_churn := 0]

  return(result[])
}

#' Initiating versus Responding per Time Window
#'
#' @description Counts, for each author and time window of `time_windows`
#' (see \code{\link{create_time_windows}}), how many issues and pull requests the
#' author opened (`initiated_count`) and how many comments the author posted on
#' issues and pull requests opened by someone else (`responded_count`). Comments on
#' an issue or pull request the author opened are counted in neither column.
#' Every author with at least one count in the analysis period gets one row per
#' window, and a window without activity has a count of 0.
#'
#' Comments whose issue or pull request is not in `issues` are not counted, since
#' who opened it is unknown. Use the issues of the whole project history, not only
#' those of the analysis period.
#' @param issues a data table of issues and pull requests, as returned by
#' \code{\link{github_parse_project_issue}} (the GitHub issues endpoint lists both).
#' It needs the columns `url`, `issue_user_login` and `created_at` (POSIXct).
#' @param comments a data table of issue and pull request comments, as returned by
#' \code{\link{github_parse_project_issue_or_pr_comments}}. It needs the columns
#' `issue_url`, `comment_user_login` and `created_at` (POSIXct).
#' @param time_windows a data table with the columns `start_datetime` and `end_datetime`,
#' obtained from \code{\link{create_time_windows}}.
#' @return a data table with the columns author_login | start_datetime | end_datetime |
#' initiated_count | responded_count
#' @export
#' @family metrics
#' @seealso \code{\link{create_time_windows}} to create `time_windows` from the project configuration file
engagement_initiating_responding <- function(issues, comments, time_windows) {
  window_id <- author_login <- opener_login <- initiated_count <- responded_count <- NULL # due to NSE notes in R CMD check
  check_required_columns(issues, c("url", "issue_user_login", "created_at"), "issues")
  check_required_columns(comments, c("issue_url", "comment_user_login", "created_at"), "comments")

  initiated <- data.table::data.table(
    author_login = issues$issue_user_login,
    window_id = time_window_id(issues$created_at, time_windows)
  )
  initiated <- initiated[!is.na(window_id), .(initiated_count = .N), by = .(author_login, window_id)]

  openers <- unique(data.table::data.table(issue_url = issues$url,
                                           opener_login = issues$issue_user_login))
  responses <- merge(data.table::data.table(issue_url = comments$issue_url,
                                            author_login = comments$comment_user_login,
                                            created_at = comments$created_at),
                     openers, by = "issue_url")
  responses <- responses[author_login != opener_login]
  responses[, window_id := time_window_id(created_at, time_windows)]
  responded <- responses[!is.na(window_id), .(responded_count = .N), by = .(author_login, window_id)]

  result <- merge(initiated, responded, by = c("author_login", "window_id"), all = TRUE)
  result <- expand_author_time_windows(result, "author_login", time_windows)
  result[is.na(initiated_count), initiated_count := 0L]
  result[is.na(responded_count), responded_count := 0L]

  return(result[])
}

#' Code Reviews of Others' Pull Requests per Time Window
#'
#' @description Counts, for each reviewer and time window of `time_windows`
#' (see \code{\link{create_time_windows}}), how many reviews the reviewer submitted
#' on pull requests opened by someone else. Each submitted review counts once,
#' whatever its state (approved, changes requested or commented). Reviews that were
#' not submitted (no `submitted_at`) and reviews on the reviewer's own pull request
#' are not counted. Every reviewer with at least one review in the analysis period
#' gets one row per window, and a window without reviews has a count of 0.
#'
#' Reviews whose pull request is not in `issues` are not counted, since who opened
#' it is unknown.
#' @param reviews a data table of pull request reviews, as returned by
#' \code{\link{github_parse_project_pull_request_reviews}}. It needs the columns
#' `reviewer`, `submitted_at` (POSIXct) and `pull_request_url`.
#' @param issues a data table of issues and pull requests, as returned by
#' \code{\link{github_parse_project_issue}}. It needs the columns `issue_number`
#' and `issue_user_login`. A pull request has the same number as an issue.
#' @param time_windows a data table with the columns `start_datetime` and `end_datetime`,
#' obtained from \code{\link{create_time_windows}}.
#' @return a data table with the columns author_login | start_datetime | end_datetime | review_count
#' @export
#' @family metrics
#' @seealso \code{\link{create_time_windows}} to create `time_windows` from the project configuration file
engagement_code_reviews <- function(reviews, issues, time_windows) {
  window_id <- author_login <- opener_login <- review_count <- submitted_at <- NULL # due to NSE notes in R CMD check
  check_required_columns(reviews, c("reviewer", "submitted_at", "pull_request_url"), "reviews")
  check_required_columns(issues, c("issue_number", "issue_user_login"), "issues")

  openers <- unique(data.table::data.table(issue_number = as.integer(issues$issue_number),
                                           opener_login = issues$issue_user_login))
  reviews_dt <- data.table::data.table(
    author_login = reviews$reviewer,
    submitted_at = reviews$submitted_at,
    issue_number = as.integer(stringi::stri_extract_last_regex(reviews$pull_request_url, "[0-9]+$"))
  )
  reviews_dt <- merge(reviews_dt[!is.na(submitted_at)], openers, by = "issue_number")
  reviews_dt <- reviews_dt[author_login != opener_login]
  reviews_dt[, window_id := time_window_id(submitted_at, time_windows)]
  result <- reviews_dt[!is.na(window_id), .(review_count = .N), by = .(author_login, window_id)]

  result <- expand_author_time_windows(result, "author_login", time_windows)
  result[is.na(review_count), review_count := 0L]

  return(result[])
}

#' Identify Responses to Developers on Issues and Pull Requests
#'
#' @description Finds, on GitHub issues and pull requests, the comments and reviews
#' that respond to a developer, using a strict rule. A comment or review responds to
#' developer D if any of these holds:
#' \itemize{
#'   \item \strong{first_response}: it is the first comment or review by someone
#'   other than D on an issue or pull request D opened. It responds to the opening
#'   post, so `prompt_at` is the issue or pull request creation time.
#'   \item \strong{mention}: it \code{@}mentions D, and D posted earlier in the
#'   same issue or pull request (opened it, commented or reviewed). `prompt_at` is
#'   D's latest post before it. A mention of someone who has not posted in the
#'   thread yet is a request, not a response, so it is not counted.
#'   \item \strong{quote}: it quotes (Markdown lines starting with ">") a line of
#'   at least 10 characters from an earlier post by D in the same issue or pull
#'   request. `prompt_at` is the time of the latest such post.
#' }
#' A post never responds to its own author. If one comment or review responds to
#' the same developer by more than one rule, it is kept once, with the latest
#' `prompt_at` (the post it most directly answers). One comment or review can
#' respond to several developers.
#'
#' Reviews without a `submitted_at` (pending) are ignored. Comments and reviews whose
#' issue or pull request is not in `issues` are ignored, since who opened it is
#' unknown. Use the issues of the whole project history.
#' @param issues a data table of issues and pull requests, as returned by
#' \code{\link{github_parse_project_issue}}. It needs the columns `url`,
#' `issue_number`, `issue_user_login`, `created_at` (POSIXct) and `body`.
#' @param comments a data table of issue and pull request comments, as returned by
#' \code{\link{github_parse_project_issue_or_pr_comments}}. It needs the columns
#' `comment_id`, `issue_url`, `comment_user_login`, `created_at` (POSIXct) and `body`.
#' @param reviews a data table of pull request reviews, as returned by
#' \code{\link{github_parse_project_pull_request_reviews}}. It needs the columns
#' `review_id`, `reviewer`, `submitted_at` (POSIXct), `pull_request_url` and `body`.
#' Pass NULL to use comments only.
#' @return a data table with one row per response and the columns
#' response_id | response_type | responder_login | author_login | issue_url |
#' rule | prompt_at | response_at | response_hours.
#' `author_login` is the developer who was responded to, and `response_type` is
#' "comment" or "review". `response_id` is the comment or review id.
#' @export
#' @family metrics
#' @seealso \code{\link{engagement_responses_received}} to count responses per time window
identify_responses_to_author <- function(issues, comments, reviews = NULL) {
  post_id <- post_type <- post_login <- post_at <- post_body <- issue_url <- NULL # due to NSE notes in R CMD check
  opener_login <- opened_at <- submitted_at <- rule <- prompt_at <- NULL
  response_at <- response_hours <- author_login <- responder_login <- NULL

  check_required_columns(issues, c("url", "issue_number", "issue_user_login", "created_at", "body"), "issues")
  check_required_columns(comments, c("comment_id", "issue_url", "comment_user_login", "created_at", "body"), "comments")

  threads <- unique(data.table::data.table(issue_url = issues$url,
                                           issue_number = as.integer(issues$issue_number),
                                           opener_login = issues$issue_user_login,
                                           opened_at = issues$created_at,
                                           opening_body = issues$body), by = "issue_url")

  # All replies (comments and submitted reviews) in one table of posts
  posts <- data.table::data.table(post_id = as.character(comments$comment_id),
                                  post_type = "comment",
                                  issue_url = comments$issue_url,
                                  post_login = comments$comment_user_login,
                                  post_at = comments$created_at,
                                  post_body = comments$body)
  if (!is.null(reviews)) {
    check_required_columns(reviews, c("review_id", "reviewer", "submitted_at", "pull_request_url", "body"), "reviews")
    review_numbers <- as.integer(stringi::stri_extract_last_regex(reviews$pull_request_url, "[0-9]+$"))
    review_posts <- data.table::data.table(
      post_id = as.character(reviews$review_id),
      post_type = "review",
      issue_url = threads$issue_url[match(review_numbers, threads$issue_number)],
      post_login = reviews$reviewer,
      post_at = reviews$submitted_at,
      post_body = reviews$body)
    posts <- rbind(posts, review_posts[!is.na(post_at)])
  }
  posts <- unique(posts[!is.na(post_login) & !is.na(post_at) & issue_url %in% threads$issue_url],
                  by = c("post_type", "post_id"))

  responses <- list()
  for (thread_url in unique(posts$issue_url)) {
    thread <- threads[issue_url == thread_url]
    replies <- posts[issue_url == thread_url][order(post_at)]
    # Every post of the thread, including the opening post, to find who posted what before
    all_posts <- rbind(data.table::data.table(post_id = NA_character_, post_type = "opening",
                                              issue_url = thread_url,
                                              post_login = thread$opener_login,
                                              post_at = thread$opened_at,
                                              post_body = thread$opening_body),
                       replies)

    # first_response: first reply by someone other than the opener
    others <- replies[post_login != thread$opener_login]
    if (nrow(others) > 0) {
      first <- others[1]
      responses[[length(responses) + 1]] <- first[, .(post_id, post_type, issue_url, post_login, post_at,
                                                       author_login = thread$opener_login,
                                                       rule = "first_response",
                                                       prompt_at = thread$opened_at)]
    }

    for (i in seq_len(nrow(replies))) {
      reply <- replies[i]
      if (is.na(reply$post_body)) next
      earlier <- all_posts[post_at < reply$post_at & post_login != reply$post_login]
      if (nrow(earlier) == 0) next

      # mention: @login of someone who posted earlier in the thread
      for (login in unique(earlier$post_login)) {
        pattern <- stringi::stri_c("(?<![A-Za-z0-9-])@", login, "(?![A-Za-z0-9-])")
        if (stringi::stri_detect_regex(reply$post_body, pattern, case_insensitive = TRUE)) {
          responses[[length(responses) + 1]] <- reply[, .(post_id, post_type, issue_url, post_login, post_at,
                                                          author_login = login,
                                                          rule = "mention",
                                                          prompt_at = max(earlier[post_login == login]$post_at))]
        }
      }

      # quote: a quoted line found in an earlier post by someone else
      body_lines <- stringi::stri_split_lines1(reply$post_body)
      quoted <- stringi::stri_trim_both(stringi::stri_replace_first_regex(
        body_lines[stringi::stri_detect_regex(body_lines, "^\\s*>")], "^\\s*>+", ""))
      quoted <- unique(quoted[stringi::stri_length(quoted) >= 10])
      if (length(quoted) == 0) next
      earlier_bodies <- stringi::stri_replace_all_regex(earlier$post_body, "\\s+", " ")
      quoted <- stringi::stri_replace_all_regex(quoted, "\\s+", " ")
      is_quoted <- vapply(earlier_bodies, function(body) {
        !is.na(body) && any(stringi::stri_detect_fixed(body, quoted))
      }, logical(1), USE.NAMES = FALSE)
      quoted_posts <- earlier[is_quoted]
      for (login in unique(quoted_posts$post_login)) {
        responses[[length(responses) + 1]] <- reply[, .(post_id, post_type, issue_url, post_login, post_at,
                                                        author_login = login,
                                                        rule = "quote",
                                                        prompt_at = max(quoted_posts[post_login == login]$post_at))]
      }
    }
  }

  result <- data.table::rbindlist(responses)
  if (nrow(result) == 0) {
    return(data.table::data.table(response_id = character(0), response_type = character(0),
                                  responder_login = character(0), author_login = character(0),
                                  issue_url = character(0), rule = character(0),
                                  prompt_at = as.POSIXct(character(0), tz = "UTC"),
                                  response_at = as.POSIXct(character(0), tz = "UTC"),
                                  response_hours = numeric(0)))
  }
  data.table::setnames(result, c("post_id", "post_type", "post_login", "post_at"),
                       c("response_id", "response_type", "responder_login", "response_at"))
  # Keep each response to the same developer once, with the latest prompt
  data.table::setorderv(result, c("response_type", "response_id", "author_login", "prompt_at"),
                        c(1, 1, 1, -1))
  result <- unique(result, by = c("response_type", "response_id", "author_login"))
  result[, response_hours := as.numeric(difftime(response_at, prompt_at, units = "hours"))]
  data.table::setorderv(result, c("response_at", "response_id", "author_login"))
  result <- result[, .(response_id, response_type, responder_login, author_login, issue_url,
                       rule, prompt_at, response_at, response_hours)]
  return(result[])
}

#' Responses Received per Time Window
#'
#' @description Counts, for each developer and time window of `time_windows`
#' (see \code{\link{create_time_windows}}), how many responses others gave to the
#' developer (`response_count`) and the median time those responses took, in hours
#' (`median_response_hours`). A response belongs to the window it was posted in.
#' Every developer who received at least one response in the analysis period gets
#' one row per window. A window without responses has a count of 0 and an NA median.
#' @param responses a data table of responses, as returned by
#' \code{\link{identify_responses_to_author}}. It needs the columns `author_login`,
#' `response_at` (POSIXct) and `response_hours`.
#' @param time_windows a data table with the columns `start_datetime` and `end_datetime`,
#' obtained from \code{\link{create_time_windows}}.
#' @return a data table with the columns author_login | start_datetime | end_datetime |
#' response_count | median_response_hours
#' @export
#' @family metrics
#' @seealso \code{\link{identify_responses_to_author}} to find the responses
engagement_responses_received <- function(responses, time_windows) {
  window_id <- response_count <- response_hours <- NULL # due to NSE notes in R CMD check
  check_required_columns(responses, c("author_login", "response_at", "response_hours"), "responses")

  dt <- data.table::data.table(author_login = responses$author_login,
                               window_id = time_window_id(responses$response_at, time_windows),
                               response_hours = responses$response_hours)
  result <- dt[!is.na(window_id), .(response_count = .N,
                                    median_response_hours = stats::median(response_hours)),
               by = .(author_login, window_id)]

  result <- expand_author_time_windows(result, "author_login", time_windows)
  result[is.na(response_count), response_count := 0L]

  return(result[])
}

# Stops with a message naming the missing columns of `dt`.
check_required_columns <- function(dt, required_columns, table_name) {
  missing_columns <- setdiff(required_columns, names(dt))
  if (length(missing_columns) > 0) {
    stop(table_name, " is missing the columns: ", paste(missing_columns, collapse = ", "))
  }
}

# Returns, for each datetime, the row number of the window in `time_windows`
# it falls in (start_datetime <= datetime < end_datetime), or NA if it falls in none.
time_window_id <- function(datetimes, time_windows) {
  if (!all(c("start_datetime", "end_datetime") %in% names(time_windows))) {
    stop("time_windows must have the columns start_datetime and end_datetime. ",
         "See create_time_windows().")
  }
  if (!inherits(datetimes, "POSIXct")) {
    stop("datetimes must be POSIXct. Got values of type '", class(datetimes)[1], "'.")
  }
  window_id <- rep(NA_integer_, length(datetimes))
  for (i in seq_len(nrow(time_windows))) {
    in_window <- !is.na(datetimes) &
      datetimes >= time_windows$start_datetime[i] &
      datetimes < time_windows$end_datetime[i]
    window_id[in_window] <- i
  }
  return(window_id)
}

# Expands a per author and window table (with a window_id column) to one row per
# author and window in `time_windows`, replacing window_id with start_datetime and
# end_datetime. Windows the author had no row in get NA in the value columns.
expand_author_time_windows <- function(author_window_values, author_column, time_windows) {
  window_id <- NULL # due to NSE notes in R CMD check
  authors <- sort(unique(author_window_values[[author_column]]))
  all_rows <- data.table::CJ(author = authors, window_id = seq_len(nrow(time_windows)))
  data.table::setnames(all_rows, "author", author_column)

  result <- merge(all_rows, author_window_values,
                  by = c(author_column, "window_id"), all.x = TRUE, sort = FALSE)
  result[, `:=`(start_datetime = time_windows$start_datetime[window_id],
                end_datetime = time_windows$end_datetime[window_id])]
  data.table::setorderv(result, c(author_column, "window_id"))
  value_columns <- setdiff(names(author_window_values), c(author_column, "window_id"))
  result <- result[, c(author_column, "start_datetime", "end_datetime", value_columns), with = FALSE]
  return(result)
}

# Stops unless polarity is a character vector of the labels "negative", "neutral"
# or "positive" (NA allowed). The legacy integer encoding (0, 1, 2) is refused.
check_sentiment_labels <- function(polarity) {
  valid_labels <- c("negative", "neutral", "positive")
  if (!is.character(polarity)) {
    stop("polarity must be a character vector with the labels ",
         paste(valid_labels, collapse = ", "),
         ". Got values of type '", class(polarity)[1], "'.")
  }
  invalid_labels <- setdiff(unique(polarity[!is.na(polarity)]), valid_labels)
  if (length(invalid_labels) > 0) {
    stop("polarity contains labels other than ",
         paste(valid_labels, collapse = ", "), ": ",
         paste(utils::head(invalid_labels, 5), collapse = ", "))
  }
  invisible(TRUE)
}

# Various imports
#' @importFrom stringi stri_c
#' @importFrom stringi stri_split_regex
#' @importFrom data.table data.table
#' @importFrom data.table is.data.table
#' @importFrom data.table as.data.table
#' @importFrom data.table :=
#' @importFrom data.table rbindlist
#' @importFrom data.table setkey
#' @importFrom data.table setkeyv
#' @importFrom data.table setnames
NULL
