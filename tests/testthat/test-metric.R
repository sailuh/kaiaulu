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

test_that("engagement sentiment share gives the positive and negative share of the project per window", {
  polarity <- c("positive", "negative", "negative", "negative", "neutral")
  result <- engagement_sentiment_share(message_time, polarity, time_windows)

  # One row per window, for the whole project
  expect_equal(nrow(result), 3)
  expect_equal(result$start_datetime, time_windows$start_datetime)
  # Window 1: one positive, one negative. Window 2: one negative. Window 3: one neutral.
  # The negative on Mar 31 is after the last complete window, so it is not counted.
  expect_equal(result$message_count, c(2L, 1L, 1L))
  expect_equal(result$share_positive, c(0.5, 0, 0))
  expect_equal(result$share_negative, c(0.5, 1, 0))
})

test_that("engagement sentiment share keeps windows without labeled messages as 0 messages and NA shares", {
  polarity <- c("positive", "positive", NA, "negative", NA)
  result <- engagement_sentiment_share(message_time, polarity, time_windows)

  expect_equal(result$message_count, c(2L, 0L, 0L))
  expect_equal(result$share_positive, c(1, NA, NA))
  expect_equal(result$share_negative, c(0, NA, NA))
})

test_that("engagement sentiment share stops on the legacy integer labels", {
  expect_error(engagement_sentiment_share(message_time, c(1L, 1L, 2L, 2L, 0L), time_windows),
               "character")
})

# Responses: issue 1 opened by alice, PR 2 opened by bob.
resp_issues <- data.table(
  url = c("https://api.github.com/repos/o/r/issues/1", "https://api.github.com/repos/o/r/issues/2"),
  issue_number = c(1L, 2L),
  issue_user_login = c("alice", "bob"),
  created_at = as.POSIXct(c("2024-01-01 00:00:00", "2024-02-05 00:00:00"), tz = "UTC"),
  body = c("The parser drops the time of day from created_at.", "Fix the parser")
)
resp_comments <- data.table(
  comment_id = c(11, 12, 13, 14, 15),
  issue_url = c(rep("https://api.github.com/repos/o/r/issues/1", 4), "https://api.github.com/repos/o/r/issues/9"),
  comment_user_login = c("alice", "bob", "carol", "alice", "bob"),
  created_at = as.POSIXct(c("2024-01-01 01:00:00", "2024-01-01 06:00:00", "2024-01-02 00:00:00",
                            "2024-01-03 00:00:00", "2024-01-04 00:00:00"), tz = "UTC"),
  body = c("Adding a log to reproduce it.",
           "I can take this.",
           "> The parser drops the time of day from created_at.\nConfirmed on my side.",
           "Thanks @carol and @dave",
           "@alice comment on a thread that is not in issues")
)
resp_reviews <- data.table(
  review_id = c(21, 22, 23),
  reviewer = c("bob", "alice", "carol"),
  submitted_at = as.POSIXct(c("2024-02-05 01:00:00", "2024-02-06 00:00:00", NA), tz = "UTC"),
  pull_request_url = rep("https://api.github.com/repos/o/r/pulls/2", 3),
  body = c("", "Looks good", "pending")
)

test_that("identify responses takes each reply as a response to the post before it", {
  result <- identify_responses_to_author(resp_issues, resp_comments, resp_reviews)

  # bob's comment 12 follows alice's comment 11 (1:00), so it responds to alice after 5 hours
  expect_equal(result[response_id == "12"]$author_login, "alice")
  expect_equal(result[response_id == "12"]$response_hours, 5)
  # carol's comment 13 follows bob's comment, and alice's comment 14 follows carol's
  expect_equal(result[response_id == "13"]$author_login, "bob")
  expect_equal(result[response_id == "13"]$response_hours, 18)
  expect_equal(result[response_id == "14"]$author_login, "carol")
  expect_equal(result[response_id == "14"]$response_hours, 24)
  # alice's review follows bob's own review on his PR, so it responds to bob
  expect_equal(result[response_id == "22"]$author_login, "bob")
  expect_equal(result[response_id == "22"]$response_type, "review")
  expect_equal(result[response_id == "22"]$response_hours, 23)
  # alice's comment after her own opening post, bob's review after his own PR, the
  # pending review and the comment on an unknown thread are not responses
  expect_false(any(c("11", "21", "23", "15") %in% result$response_id))
  expect_equal(nrow(result), 4)
})

test_that("identify responses does not count a reply to oneself", {
  comments <- data.table(
    comment_id = c(31, 32, 33),
    issue_url = rep("https://api.github.com/repos/o/r/issues/1", 3),
    comment_user_login = c("bob", "bob", "alice"),
    created_at = as.POSIXct(c("2024-01-01 02:00:00", "2024-01-01 03:00:00", "2024-01-01 07:00:00"), tz = "UTC")
  )
  result <- identify_responses_to_author(resp_issues, comments)

  # bob responds to alice's opening post, then follows himself, then alice responds to bob's last comment
  expect_equal(result$response_id, c("31", "33"))
  expect_equal(result$author_login, c("alice", "bob"))
  expect_equal(result$response_hours, c(2, 4))
})

test_that("engagement responses received counts responses and median hours per window", {
  responses <- identify_responses_to_author(resp_issues, resp_comments, resp_reviews)
  result <- engagement_responses_received(responses, time_windows)

  # Window 1 (Jan 1 to Jan 31): alice, bob and carol get 1 response each. Window 2: bob gets 1.
  expect_equal(result[author_login == "alice"]$response_count, c(1L, 0L, 0L))
  expect_equal(result[author_login == "alice"]$median_response_hours[1], 5)
  expect_true(is.na(result[author_login == "alice"]$median_response_hours[2]))
  expect_equal(result[author_login == "bob"]$response_count, c(1L, 1L, 0L))
  expect_equal(result[author_login == "bob"]$median_response_hours[1:2], c(18, 23))
  expect_equal(result[author_login == "carol"]$median_response_hours[1], 24)
})

test_that("identify responses stops on missing columns", {
  expect_error(identify_responses_to_author(resp_issues[, -"issue_user_login"], resp_comments), "issue_user_login")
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

# Issues and pull requests (the GitHub issues endpoint lists both):
# #1 opened by alice in window 1, #2 opened by bob in window 2,
# #3 opened by alice before the analysis period.
issue_url <- function(number) paste0("https://api.github.com/repos/o/r/issues/", number)
gh_issues <- data.table(url = issue_url(1:3),
                        issue_number = 1:3,
                        issue_user_login = c("alice", "bob", "alice"),
                        created_at = as.POSIXct(c("2024-01-05", "2024-02-05", "2023-12-01"), tz = "UTC"))

test_that("initiating versus responding counts opened threads and comments on others' threads", {
  gh_comments <- data.table(
    issue_url = issue_url(c(1, 1, 2, 3, 9)),
    # bob answers alice's #1, alice comments on her own #1, alice answers bob's #2,
    # bob answers alice's #3 (opened before the period), carol comments on #9 (unknown thread)
    comment_user_login = c("bob", "alice", "alice", "bob", "carol"),
    created_at = as.POSIXct(c("2024-01-06", "2024-01-07", "2024-02-06", "2024-03-05", "2024-01-08"), tz = "UTC"))

  result <- engagement_initiating_responding(gh_issues, gh_comments, time_windows)

  # carol is not counted, since who opened #9 is unknown
  expect_equal(sort(unique(result$author_login)), c("alice", "bob"))
  expect_equal(nrow(result), 2 * 3)
  alice <- result[author_login == "alice"]
  expect_equal(alice$initiated_count, c(1L, 0L, 0L))
  # The comment on her own #1 is not a response
  expect_equal(alice$responded_count, c(0L, 1L, 0L))
  bob <- result[author_login == "bob"]
  expect_equal(bob$initiated_count, c(0L, 1L, 0L))
  expect_equal(bob$responded_count, c(1L, 0L, 1L))
})

test_that("initiating versus responding stops on missing columns", {
  expect_error(engagement_initiating_responding(gh_issues[, .(url, created_at)],
                                                data.table(issue_url = character(0),
                                                           comment_user_login = character(0),
                                                           created_at = as.POSIXct(character(0), tz = "UTC")),
                                                time_windows),
               "issue_user_login")
})

test_that("code reviews counts submitted reviews on others' pull requests", {
  pull_url <- function(number) paste0("https://api.github.com/repos/o/r/pulls/", number)
  gh_reviews <- data.table(
    # bob reviews alice's #1 twice, alice reviews her own #1, alice reviews bob's #2,
    # bob leaves a pending review on #3 (never submitted)
    reviewer = c("bob", "bob", "alice", "alice", "bob"),
    submitted_at = as.POSIXct(c("2024-01-06", "2024-03-02", "2024-01-07", "2024-02-06", NA), tz = "UTC"),
    pull_request_url = pull_url(c(1, 1, 1, 2, 3)),
    state = c("COMMENTED", "APPROVED", "COMMENTED", "CHANGES_REQUESTED", "PENDING"))

  result <- engagement_code_reviews(gh_reviews, gh_issues, time_windows)

  expect_equal(nrow(result), 2 * 3)
  expect_equal(result[author_login == "bob"]$review_count, c(1L, 0L, 1L))
  expect_equal(result[author_login == "alice"]$review_count, c(0L, 1L, 0L))
})
