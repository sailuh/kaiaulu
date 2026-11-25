test_that("filter_by_reply_author_substring removes matching authors", {
  replies <- data.table::data.table(
    comment_user_login = c("alice", "dependabot[bot]", "Codecov-Bot", NA),
    body = c("a", "b", "c", "d")
  )
  result <- filter_by_reply_author_substring(replies, "bot",
                                             file_column_name = "comment_user_login",
                                             case_insensitive = TRUE)
  expect_equal(result$body, c("a", "d"))
})

test_that("filter_by_reply_author_substring respects case sensitivity", {
  replies <- data.table::data.table(
    comment_user_login = c("alice", "Codecov-Bot")
  )
  result <- filter_by_reply_author_substring(replies, "bot",
                                             file_column_name = "comment_user_login",
                                             case_insensitive = FALSE)
  expect_equal(result$comment_user_login, c("alice", "Codecov-Bot"))
})

test_that("filter_by_reply_author_substring stops on a missing column", {
  replies <- data.table::data.table(author = "alice")
  expect_error(filter_by_reply_author_substring(replies, "bot",
                                                file_column_name = "comment_user_login",
                                                case_insensitive = TRUE))
})
