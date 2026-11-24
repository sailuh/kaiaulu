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


# Engagement sentiment: one author, three messages in the first 30 days and one
# message 70 days later (the last message only closes the windows).
sentiment_time <- as.POSIXct(c("2024-01-01", "2024-01-11", "2024-02-10", "2024-03-11"),
                             tz = "UTC")
sentiment_author <- rep("Author A <a@example.com>", 4)

test_that("engagement sentiment averages string labels per complete window", {
  polarity <- c("positive", "positive", "negative", "neutral")
  result <- engagement_sentiment(sentiment_time, sentiment_author, polarity, lag = 30)

  # Window 1 (Jan 1 to Jan 31): two positives. Window 2 (Jan 31 to Mar 1): one negative.
  # Window 3 (Mar 1 to Mar 31) ends after the last message, so it is not complete.
  expect_equal(result$aggregate_polarity, c(1, -1))
  expect_equal(nrow(result), 2)
})

test_that("engagement sentiment stops on the legacy integer labels", {
  polarity <- c(1L, 1L, 2L, 0L)
  expect_error(engagement_sentiment(sentiment_time, sentiment_author, polarity, lag = 30),
               "character")
})

test_that("engagement sentiment stops on unknown string labels", {
  polarity <- c("positive", "pos", "negative", "neutral")
  expect_error(engagement_sentiment(sentiment_time, sentiment_author, polarity, lag = 30),
               "pos")
})

test_that("engagement sentiment ignores NA labels", {
  polarity <- c("positive", NA, "negative", "neutral")
  result <- engagement_sentiment(sentiment_time, sentiment_author, polarity, lag = 30)
  expect_equal(result$aggregate_polarity, c(1, -1))
})
