jira_issues <- data.table(issue_status=c("Closed","Open","Closed"),
                          issue_type=c("Bug","Bug","Feature"),
                          issue_key=c("ISSUE-1","ISSUE-2","ISSUE-3"))

project_git <- data.table(file_pathname = c("file_a","file_a","file_a","file_a"),
                          commit_message_id = c("ISSUE-1","ISSUE-1","ISSUE-2","ISSUE-3"),
                          lines_added = c(1,3,5,7),
                          lines_removed = c(0,0,0,0))

test_that("file bug frequency counts a file's number of commits linked to closed bugs", {
  file_bug_frequency <- metric_file_bug_frequency(project_git,jira_issues)

  # ISSUE-1 and ISSUE-2
  expect_equal(file_bug_frequency[file_pathname == "file_a"]$file_bug_frequency,2)
})

test_that("file non bug frequency counts a file's number of commits linked to closed non-bugs", {
  file_non_bug_frequency <- metric_file_non_bug_frequency(project_git,jira_issues)

  # ISSUE-3
  expect_equal(file_non_bug_frequency[file_pathname == "file_a"]$file_non_bug_frequency,1)
})

test_that("file non bug churn sums a file's churn linked to closed non-bugs", {
  file_non_bug_churn <- metric_file_non_bug_churn(project_git,jira_issues)

  # ISSUE 1 and ISSUE 2
  expect_equal(file_non_bug_churn[file_pathname == "file_a"]$file_non_bug_churn,7)
})

test_that("file bug churn sums a file's churn linked to closed bugs", {
  file_bug_churn <- metric_file_bug_churn(project_git,jira_issues)
  expect_equal(file_bug_churn[file_pathname == "file_a"]$file_bug_churn,1+3)
})


test_that("file churn is greather than the sum of file churn + file non bug churn if commits include open issues", {


  project_git_churn <- metric_churn_per_commit_per_file(project_git)

  file_bug_churn <- metric_file_bug_churn(project_git,jira_issues)
  file_non_bug_churn <- metric_file_non_bug_churn(project_git,jira_issues)
  file_churn <- metric_file_churn(project_git)

  file_a_bug_churn <- file_bug_churn[file_pathname == "file_a"]$file_bug_churn
  file_a_non_bug_churn <- file_non_bug_churn[file_pathname == "file_a"]$file_non_bug_churn
  file_a_churn <- file_churn[file_pathname == "file_a"]$file_churn

  # ISSUE-4 is counted in file_churn, but ISSUE-4 is not counted in neither bug_churn or non_bug_churn
  expect_gt(file_a_churn,file_a_bug_churn + file_a_non_bug_churn)

})


# Rolling window metrics. The analysis period Jan 1 to Apr 1 2024 with 30 day windows
# gives three windows: Jan 1 to Jan 31, Jan 31 to Mar 1, Mar 1 to Mar 31.
# Mar 31 to Apr 1 is shorter than 30 days, so it is dropped.
time_windows <- create_time_windows(as.POSIXct("2024-01-01", tz = "UTC"),
                                    as.POSIXct("2024-04-01", tz = "UTC"),
                                    size_days = 30)

test_that("time windows are consecutive, non-overlapping and drop the incomplete last window", {
  expect_equal(nrow(time_windows), 3)
  expect_equal(time_windows$start_datetime,
               as.POSIXct(c("2024-01-01", "2024-01-31", "2024-03-01"), tz = "UTC"))
  expect_equal(time_windows$end_datetime,
               as.POSIXct(c("2024-01-31", "2024-03-01", "2024-03-31"), tz = "UTC"))
})

test_that("time windows stop on a period that ends before it starts", {
  expect_error(create_time_windows(as.POSIXct("2024-04-01", tz = "UTC"),
                                   as.POSIXct("2024-01-01", tz = "UTC"),
                                   size_days = 30),
               "before")
})

# Messages: Author A writes in window 1 and 2 (and once on Mar 31, outside all windows).
# Author B writes only in window 3.
message_time <- as.POSIXct(c("2024-01-01", "2024-01-11", "2024-02-10", "2024-03-31",
                             "2024-03-11"), tz = "UTC")
message_author <- c(rep("Author A <a@example.com>", 4), "Author B <b@example.com>")

test_that("engagement communication counts messages per author and window, keeping empty windows as 0", {
  result <- engagement_communication(message_time, message_author, time_windows)

  # Every author has a row for every window
  expect_equal(nrow(result), 2 * 3)
  expect_equal(result[author_login == "Author A <a@example.com>"]$message_count, c(2L, 1L, 0L))
  expect_equal(result[author_login == "Author B <b@example.com>"]$message_count, c(0L, 0L, 1L))
  expect_equal(result[author_login == "Author B <b@example.com>"]$start_datetime,
               time_windows$start_datetime)
})

test_that("engagement sentiment averages string labels per window, with NA for empty windows", {
  polarity <- c("positive", "positive", "negative", "negative", "neutral")
  result <- engagement_sentiment(message_time, message_author, polarity, time_windows)

  expect_equal(nrow(result), 2 * 3)
  # Window 1: two positives. Window 2: one negative. Window 3: no message.
  # The negative on Mar 31 is after the last complete window, so it is not counted.
  expect_equal(result[user_name_email == "Author A <a@example.com>"]$aggregate_polarity, c(1, -1, NA))
  expect_equal(result[user_name_email == "Author B <b@example.com>"]$aggregate_polarity, c(NA, NA, 0))
})

test_that("engagement sentiment stops on the legacy integer labels", {
  polarity <- c(1L, 1L, 2L, 2L, 0L)
  expect_error(engagement_sentiment(message_time, message_author, polarity, time_windows),
               "character")
})

test_that("engagement sentiment stops on unknown string labels", {
  polarity <- c("positive", "pos", "negative", "negative", "neutral")
  expect_error(engagement_sentiment(message_time, message_author, polarity, time_windows),
               "pos")
})

test_that("engagement sentiment ignores NA labels", {
  polarity <- c("positive", NA, "negative", "negative", NA)
  result <- engagement_sentiment(message_time, message_author, polarity, time_windows)
  expect_equal(result[user_name_email == "Author A <a@example.com>"]$aggregate_polarity, c(1, -1, NA))
  # Author B's only message has no label
  expect_equal(result[user_name_email == "Author B <b@example.com>"]$aggregate_polarity, c(NA_real_, NA_real_, NA_real_))
})

# Git log: Author A makes commit c1 (two files) in window 1 and c2 in window 3.
# Author B makes commit c3 in window 2.
window_git <- data.table(
  author_name_email = c("Author A <a@example.com>", "Author A <a@example.com>",
                        "Author A <a@example.com>", "Author B <b@example.com>"),
  author_datetimetz = as.POSIXct(c("2024-01-05", "2024-01-05", "2024-03-05", "2024-02-05"), tz = "UTC"),
  commit_hash = c("c1", "c1", "c2", "c3"),
  file_pathname = c("file_a", "file_b", "file_a", "file_a"),
  lines_added = c("3", "2", "1", "4"),
  lines_removed = c("1", "0", "1", "0")
)

test_that("productivity author commits counts unique commits per window, keeping empty windows as 0", {
  result <- productivity_author_commits(window_git, time_windows)

  expect_equal(nrow(result), 2 * 3)
  expect_equal(result[author_name_email == "Author A <a@example.com>"]$author_total_commits, c(1L, 0L, 1L))
  expect_equal(result[author_name_email == "Author B <b@example.com>"]$author_total_commits, c(0L, 1L, 0L))
})

test_that("productivity author churn sums churn per window, keeping empty windows as 0", {
  result <- productivity_author_churn(window_git, time_windows)

  expect_equal(nrow(result), 2 * 3)
  author_a <- result[author_name_email == "Author A <a@example.com>"]
  expect_equal(author_a$lines_added, c(5, 0, 1))
  expect_equal(author_a$lines_removed, c(1, 0, 1))
  expect_equal(author_a$author_churn, c(6, 0, 2))
  expect_equal(result[author_name_email == "Author B <b@example.com>"]$author_churn, c(0, 4, 0))
})
