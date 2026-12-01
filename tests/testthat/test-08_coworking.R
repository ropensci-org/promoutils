test_that("cw_details()", {
  skip_on_ci()
  skip_on_runiverse()

  expect_silent(d <- cw_details(which = "next"))
  expect_s3_class(d, "data.frame")
  expect_named(d, c("title", "body", "date", "tz", "theme", "cohost"))
})


test_that("cw_issue()", {
  skip_on_ci()
  skip_on_runiverse()

  expect_error(cw_issue("2023-11", dry_run = TRUE), "Invalid date")

  with_mocked_bindings(
    cw_details = function(...) {
      data.frame(
        title = "[Coworking]",
        body = "Theme...",
        date = "2025-01-01",
        tz = "Europe Central",
        theme = "Test theme",
        cohost = "Best ever"
      )
    },
    code = {
      expect_message(cw_issue("2025-01-01", dry_run = TRUE), "Post") |>
        suppressMessages()

      expect_message(cw_issue(dry_run = TRUE), "Post") |>
        suppressMessages()
    }
  )
})

test_that("cw_event()", {
  skip_on_ci()

  with_mocked_bindings(
    cw_details = function(...) {
      data.frame(
        title = "[Coworking]",
        body = "Theme...",
        date = "2025-01-01",
        tz = "Americas Pacific",
        theme = "Test theme",
        cohost = "Best ever"
      )
    },
    code = {
      expect_silent(e <- cw_event("2025-01", dry_run = TRUE))
      expect_true(is.character(e))
    }
  )

  with_mocked_bindings(
    cw_details = function(...) {
      data.frame(
        title = "[Coworking]",
        body = "Theme...",
        date = "2025-01-01",
        tz = "Americas",
        theme = "Test theme",
        cohost = "Best ever"
      )
    },
    code = {
      expect_error(
        cw_event("2025-01", dry_run = TRUE),
        "`tz` \\(NA\\) not in `OlsonNames\\(\\)`"
      )
    }
  )
})

test_that("cw_socials()", {
  d <- data.frame(
    theme = "test",
    time = "Next week",
    date_local = lubridate::as_datetime("2025-07-01 10:00:00"),
    action1 = "test",
    event_url = "https"
  )
  s <- list(
    "linkedin" = "Test ",
    "mastodon" = "@test",
    "bluesky" = "",
    "slack" = ""
  )

  expect_output(
    cw_socials(
      deets = d,
      host = s,
      cohost = s,
      which = c("buffer_hour", "buffer_week"),
      post_time = NULL,
      dry_run = TRUE
    )
  )
})

test_that("cw_slack()", {
  d <- data.frame(
    theme = "test",
    time = "Next week",
    date_local = lubridate::as_datetime("2025-07-01 10:00:00"),
    action1 = "test",
    event_url = "https"
  )
  s <- list(
    "linkedin" = "Test ",
    "mastodon" = "@test",
    "bluesky" = "",
    "slack" = "UXXXXXX"
  )

  expect_output(
    cw_slack(
      deets = d,
      host = s,
      cohost = s,
      which = c("slack_hour", "slack_week", "sister_slack_week"),
      post_time = NULL,
      posters_tz = Sys.timezone(),
      dry_run = TRUE
    )
  )
})

# REMOVE???
#
# test_that("cw_slack_hour()", {
#   with_mocked_bindings(
#     cw_times = function(...) {
#       data.frame(
#         date = Sys.Date() + 3,
#         tz = "Europe/Paris"
#       )
#     },
#     slack_messages = function(...) {
#       data.frame(
#         text = "Join us for Social Coworking",
#         user = "UNRAUCMTK",
#         time = Sys.Date()
#       )
#     },
#     cw_slack_msg_link = function(...) c("URL1", "URL2"),
#     code = {
#       cw_slack_hour(dry_run = TRUE) |>
#         # First channel
#         expect_message("Slack") |>
#         expect_message("When:") |>
#         expect_message("See you in an hour") |>
#         expect_message("#general") |>
#         # Second channel
#         expect_message("Slack") |>
#         expect_message("When:") |>
#         expect_message("See you in an hour") |>
#         expect_message("#co-working") |>
#         suppressMessages()
#     }
#   )
# })

test_that("slides_link()", {
  expect_silent(cw_slides_link())
})
