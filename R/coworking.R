#' Create Coworking To-Dos
#'
#' Create a GitHub issue in a repository listing the Coworking ToDos. If no date
#' or timezone, picks the next appropriate date (first Tuesday of the month
#' following an existing coworking issue) and next appropriate timezone (cycling
#' through America, Europe, and Australia) automatically.
#'
#' @param date Character. Date of next event (if NULL picks next first Tuesday).
#' @param tz Character. Timezone of next event (if NULL picks next in order).
#' @param theme Character. Name of theme, if unknown, uses XXXX placeholder
#' @param cohost Character. Name of cohost, if unknown, uses XXXX placeholder
#' @param repo Character. GitHub repository including owner (e.g.,
#'   `rosadmin/comms`)
#' @param dry_run Logical. Whether to really create the issue or just return the
#'   text.
#'
#' @return Nothing
#'
#' @export
#'
#' @examplesIf interactive()
#' cw_issue(dry_run = TRUE)

cw_issue <- function(
  date = NULL,
  tz = NULL,
  theme = "XXXX",
  cohost = "XXXX",
  repo = "rosadmin/comms",
  dry_run = FALSE
) {
  # Get last posted Coworking Session
  t <- cw_details(which = "last")

  # Find the date/time of the next
  if (is.null(date)) {
    date <- next_date(t$date)
  } else {
    date <- suppressWarnings(lubridate::as_date(date))
    if (is.na(date)) {
      cli::cli_abort(
        c(
          "Invalid date",
          "*" = "Date must include day of the month.",
          "*" = "Use NULL for automatic assignment"
        )
      )
    }
  }

  if (is.null(tz)) {
    tz <- which(t$tz == cw_tz()$tz_nice) + 1
    if (tz > 3) {
      tz <- tz - 3
    }
    tz <- cw_tz()$tz_nice[tz]
  }

  # Prepare details
  title <- glue::glue("[Coworking] - {date} - {theme}")
  link <- glue::glue(
    "https://ropensci.org/events/coworking-{format(date, '%Y-%m')}"
  )

  # Fill in issue template with details
  body <- glue::glue(template("cw_checklist"))

  # Create issue
  repo <- gh_split_repo(repo)

  gh_issue_post(
    title = title,
    body = body,
    labels = "coworking",
    owner = repo[1],
    repo = repo[2],
    dry_run = dry_run
  )
}

#' Create a draft event for coworking
#'
#' Creates a draft coworking event for the roweb3 website. All details pulled
#' from the coworking todo list issue in `rosadmin/comms`. See `cw_issue()`.
#'
#' @param date Character/Date. Date of the coworking event to create
#' @param dry_run Logical. Whether to really create the event or just return the
#'   text.
#'
#' @export
cw_event <- function(date, dry_run = FALSE) {
  # Get issue
  e <- cw_details(which = date)

  # Get details
  details <- cw_times(e) |>
    # Split multiple hosts
    dplyr::mutate(
      cohost = list(stringr::str_split_1(.data$cohost, pattern = "\\band\\b")),
      cohost = purrr::map(.data$cohost, \(x) {
        glue::glue_collapse(x, sep = "\n  -")
      })
    )

  if (!dry_run) {
    dir <- "./content/events/"
    if (!dir.exists(dir)) {
      cli::cli_abort(c(
        "Directory {dir} doesn't exist",
        "Are you running this in `roweb3`?"
      ))
    }
    f <- file.path(
      dir,
      glue::glue("{lubridate::as_date(details$date)}-{details$slug}.md")
    )
  } else {
    f <- "DRY RUN"
  }

  yaml <- glue::glue_data(details, template("cw_event_yml"), .sep = "\n")
  body <- glue::glue_data(details, template("cw_event_body"), .sep = "\n")

  e <- paste0(yaml, "\n\n", body)
  if (dry_run) {
    e
  } else {
    writeLines(e, f)
  }

  f
}

cw_times <- function(details) {
  dates <- cw_tz()

  details <- details |>
    dplyr::rename("tz_nice" = "tz") |>
    dplyr::left_join(dates, by = "tz_nice")

  if (!details$tz %in% OlsonNames()) {
    cli::cli_abort("`tz` ({details$tz}) not in `OlsonNames()`")
  }

  details |>
    dplyr::mutate(
      tz_nice = stats::setNames(.data$tz_nice, .data$tz),
      time = stats::setNames(.data$time, .data$tz),
      date = lubridate::ymd_h(paste(.data$date, .data$time), tz = .data$tz),
      date_utc = lubridate::with_tz(.data$date, "UTC"),
      date_utc_end = lubridate::format_ISO8601(
        .data$date_utc + lubridate::hours(2)
      ),
      date_nice = glue::glue(
        "{format(date, '%A %B %d, %H:00')} ",
        "{.data$tz_nice[[.data$tz]]} ({format(.data$date_utc, '%H')}:00 UTC)"
      ),
      date_utc = lubridate::format_ISO8601(.data$date_utc),
      slug = glue::glue("coworking-{format(.data$date, '%Y-%m')}")
    )
}


#' Create a draft post for coworking
#'
#' Creates draft posts for Bluesky, Mastodon, and LinkedIn (through Buffer) and
#' Slack (through Slack API, and text for copy/paste to other Slack spaces).
#'
#' @param date Character/Date. Date of the coworking event (local)
#' @param host List. Named list of social media handles for the host, must include
#'   "mastodon", "bluesky", "linkedin", and "slack". Where there is no handle,
#'   use the host's full name.
#' @param cohost List. Named list of social media handles for the cohost. must include
#'   "mastodon", "bluesky", "linkedin", and "slack". Where there is no handle,
#'   use the cohost's full name.
#' @param post_time Character/Time. Time at which to post. If NULL, time is set
#'   by 1 week or 1 hour before the event date.
#' @param posters_tz Character. Timezone of poster. Required for getting the
#'   time at which to post Slack messages as these are posted in the local
#'   timezone.
#' @param which Character Vector. List of posts to make.
#' @param branch Character. Branch name if not on main.
#'
#' @inheritParams common_docs
#'
#' @export
#'
#' @examples
#' cw_posts(
#'   "2023-07-04",
#'   cohost = list(
#'     "mastodon" = "@cohost@mastodon.org",
#'     "bluesky" = "@cohost@bsky.social",
#'     "linkedin" = "Cohost",
#'     "slack" = "UXXXXXXX"
#'   ),
#'   dry_run = TRUE
#' )
#'
#' \dontrun{
#'   cw_posts(
#'     "2023-07-04",
#'      cohost = list(
#'       "mastodon" = "@cohost@mastodon.org",
#'       "bluesky" = "@cohost@bsky.social",
#'       "linkedin" = "Cohost",
#'       slack = "UXXXXXXX"
#'     )
#'   )
#' }

cw_posts <- function(
  date,
  host = list(
    "mastodon" = "@steffilazerte@fosstodon.org",
    "slack" = "UNRAUCMTK",
    "linkedin" = "Steffi LaZerte",
    "bluesky" = "@steffilazerte.bsky.social"
  ),
  cohost,
  post_time = NULL,
  posters_tz = Sys.timezone(),
  which = c(
    "buffer_week",
    "buffer_hour",
    "slack_week",
    "slack_hour",
    "sister_slack_week"
  ),
  test_run = FALSE,
  dry_run = FALSE,
  print = TRUE,
  branch = NULL
) {
  if (test_run) {
    dry_run <- TRUE
  }

  host <- socials_df_to_list(host)
  cohost <- socials_df_to_list(cohost)

  i <- gh_cache(
    "/repos/{owner}/{repo}/contents/content/events",
    ref = branch,
    owner = "ropensci",
    repo = "roweb3"
  )

  event <- dplyr::tibble(
    name = purrr::map_chr(i, "name"),
    download_url = purrr::map_chr(i, "download_url")
  ) |>
    dplyr::mutate(
      date = stringr::str_extract(.data$name, "\\d{4}-\\d{2}-\\d{2}"),
      date = lubridate::ymd(.data$date)
    ) |>
    dplyr::filter(
      stringr::str_detect(.data$name, "coworking"),
      stringr::str_detect(.data$date, .env$date)
    )

  if (nrow(event) > 1) {
    cli::cli_abort(
      c(
        "Detected more than one coworking event with this date:",
        rlang::set_names(event$name, "*")
      )
    )
  }

  event <- event |>
    dplyr::mutate(
      content = purrr::map(
        .data$download_url,
        ~ {
          x <- readLines(.x, n = 60)
          x[x != ""]
        }
      ),
      yaml_end = purrr::map_dbl(.data$content, \(x) {
        stringr::str_which(x, "---")[2]
      }),
      yaml = purrr::map2(.data$content, .data$yaml_end, \(x, y) {
        x[1:y] |> paste0(collapse = "\n")
      })
    )

  tz <- stringr::str_extract(
    event$content[[1]],
    glue::glue_collapse(cw_tz()$tz_nice, sep = "|")
  ) |> # Match tz
    stats::na.omit() |>
    cw_tz() # Convert tz to Olson Names

  if (!tz %in% OlsonNames()) {
    cli::cli_abort("Couldn't detect timezone")
  }

  cli::cli_h1("Coworking - Timezone: {tz}")

  deets <- yaml::read_yaml(text = event$yaml[[1]]) |>
    purrr::keep_at(c("title", "dateStart", "title")) |>
    dplyr::as_tibble() |>
    dplyr::rename("date_UTC" = "dateStart", "theme" = "title") |>
    dplyr::mutate(
      action1 = purrr::map(
        event$content,
        ~ .x[stringr::str_which(.x, "### Cowork") + 1:2]
      ),
      action1 = purrr::map_chr(
        .data$action1,
        ~ glue::glue_collapse(.x, sep = "\n")
      ),
      tz_txt = cw_tz(.env$tz), # Convert to nice tz
      date_UTC = lubridate::as_datetime(.data$date_UTC),
      date_local = lubridate::with_tz(.data$date_UTC, tz = .env$tz),
      theme = stringr::str_remove(
        .data$theme,
        "Social Coworking and Office Hours - "
      ),
      time = paste0(
        stringr::str_trim(format(.data$date_local, "%A %B")),
        " ",
        nth_day(lubridate::day(.data$date_local)),
        " ",
        format(.data$date_local, "%H:00"),
        " ",
        .data$tz_txt,
        " (",
        format(.data$date_UTC, "%H:00"),
        " UTC)"
      ),
      event_url = glue::glue(
        "https://ropensci.org/events/coworking-{substr(date, 1,7)}/"
      )
    )

  # Open event for comparison
  utils::browseURL(deets$event_url[1])

  Sys.sleep(1) # Give time for event to open first

  cw_socials(deets, host, cohost, post_time, which, dry_run)
  cw_slack(
    deets,
    posters_tz,
    host,
    cohost,
    post_time,
    which,
    test_run,
    dry_run,
    print
  )

  invisible()
}

cw_socials <- function(deets, host, cohost, post_time, which, dry_run) {
  w <- stringr::str_subset(which, "buffer") |>
    stringr::str_extract("week|hour")

  if (length(w) == 0) {
    return(NULL)
  }

  purrr::walk(w, \(t) {
    template <- if (t == "week") "cw_social_week" else "cw_social_hour"
    before <- if (t == "week") lubridate::weeks(1) else lubridate::hours(1)

    body <- glue::glue_data(deets, template(template), .sep = "\n")
    time <- deets$date_local[1] - before
    if (!is.null(post_time)) {
      if (is.character(post_time)) {
        time <- lubridate::ymd_hm(post_time, tz = Sys.timezone())
      } else {
        time <- post_time
      }
    }

    buffer_posts_write(
      body = body,
      when = time,
      dry_run = dry_run,
      host = host,
      cohost = cohost
    )
  })
}

cw_slack <- function(
  deets,
  posters_tz,
  host,
  cohost,
  post_time,
  which,
  test_run = FALSE,
  dry_run = FALSE,
  print = FALSE
) {
  if (length(host) > 1) {
    host_sister <- host$linkedin
    host <- toupper(host$slack)
    cohost_sister <- cohost$linkedin
    cohost <- toupper(cohost$slack)
    if (!stringr::str_detect(cohost, "^U[0-9A-Z]+")) {
      cli::cli_abort("Cohost Slack ID name not provided", call = NULL)
    }
  }

  channels <- if (test_run) "#testing-api" else c("#general", "#co-working")

  w <- stringr::str_subset(which, "^slack") |>
    stringr::str_extract("week|hour")

  if (length(w) > 0) {
    purrr::walk(w, \(t) {
      template <- if (t == "week") "cw_slack_week" else "cw_slack_hour"
      before <- if (t == "week") lubridate::weeks(1) else lubridate::hours(1)

      body <- glue::glue_data(deets, template(template), .sep = "\n")
      time <- deets$date_local[1] - before
      time <- lubridate::with_tz(time, posters_tz)

      if (!is.null(post_time)) {
        if (is.character(post_time)) {
          time <- lubridate::ymd_hm(post_time, tz = posters_tz)
        } else {
          time <- post_time
        }
      }

      if (is.null(post_time)) {
        time <- lubridate::ymd_hm(post_time)
      }

      for (c in channels) {
        slack_posts_write(body, time, posters_tz, channel = c, dry_run)
      }
    })
  }

  if ("sister_slack_week" %in% which) {
    # Use linkedin handle for Sister Slacks (i.e. Full names)
    body_sister <- glue::glue_data(
      deets,
      template("cw_slack_sister"),
      .sep = "\n"
    )
    copy(body_sister, "Sister-Slack messages", print = print)
    cli::cli_alert_info("Post on {deets$date_local[1] - lubridate::weeks(2)}")
  }
}

#' Schedule 1-hour before messages on rOpenSci Slack
#'
#' Will only work if running between the time that the 1-week message was posted
#' and the start of the coworking.
#'
#' @param user Character. Slack user id.
#' @param test_run Logical. Whether to run a test of this message posting to the
#' test channel.
#' @param dry_run Logical. Whether to do a dry run, print the message only.
#' @param call Environment. Parent environment for messaging.
#'
#' @inheritParams common_docs
#'
#' @returns Nothing
#' @export
#'
#' @examplesIf interactive()
#' cw_slack_hour_msg(test_run = TRUE)
#' cw_slack_hour_msg(dry_run = TRUE)

cw_slack_hour_msg <- function(
  user = "UNRAUCMTK",
  test_run = FALSE,
  dry_run = FALSE,
  print = FALSE,
  call = rlang::caller_env()
) {
  # CONSIDER REMOVING ---------------------------------------

  # Get date of upcoming coworking session
  dt <- cw_details() |>
    cw_times() |>
    dplyr::select("date", "tz")

  if (is.null(dt$date) || dt$date < Sys.Date()) {
    cli::cli_abort("Either event isn't posted or is passed", call = call)
  }

  msg_links <- c(
    cw_slack_msg_link("C026GCWKA", user = user), #general
    cw_slack_msg_link("C0152F1SKAP", user = user) #coworking
  )

  body <- glue::glue(
    "See you in an hour :wink:",
    "",
    "{msg_links}",
    .sep = "\n"
  )

  if (test_run) {
    slack_posts_write(
      body[1],
      when = dt$date - lubridate::hours(1),
      tz = dt$tz,
      channel = "#testing-api"
    )
    slack_posts_write(
      body[2],
      when = dt$date - lubridate::hours(1),
      tz = dt$tz,
      channel = "#testing-api"
    )
  } else {
    # Remove previously scheduled posts from #admin-scheduled
    if (!dry_run) {
      slack_cleanup()
    }

    slack_posts_write(
      body[1],
      when = dt$date - lubridate::hours(1),
      tz = dt$tz,
      channel = "#general",
      dry_run = dry_run
    )

    slack_posts_write(
      body[2],
      when = dt$date - lubridate::hours(1),
      tz = dt$tz,
      channel = "#co-working",
      dry_run = dry_run
    )
  }
}

cw_slack_msg_link <- function(channel_id, user, call = rlang::caller_env()) {
  prev_msgs <- slack_messages(channel_id = channel_id) |>
    dplyr::mutate(
      hour = stringr::str_detect(.data$text, "See you in an hour :wink:"),
      week = stringr::str_detect(.data$text, "Join us for Social Coworking")
    ) |>
    dplyr::filter(
      .data$user == .env$user,
      .data$hour | .data$week,
      .data$time > Sys.Date() - months(1)
    )

  if (prev_msgs$hour[1]) {
    cli::cli_abort(
      "Haven't posted the one-week before announcement yet",
      call = call
    )
  }

  # Create message link
  slack_permalink(ts = prev_msgs$ts[1], channel = prev_msgs$channel[1])
}

#' Fetch details about coworking sessions
#'
#' @param which Character/Date. "next" to fetch details on the next coworking
#'   session, "last" to fetch details on the last scheduled (in future)
#'   coworking session, or a Date fetch details for a specific coworking
#'   session.
#'
#' @return Data frame with coworking event details
#' @export
#' @examplesIf interactive()
#' cw_details()
#' # cw_details("2023-11") # Only works for events in the future

cw_details <- function(which = "next") {
  i <- gh_issue_fetch(repo = "comms", labels = "coworking", state = "open")

  d <- data.frame(
    title = purrr::map_chr(i, "title"),
    body = purrr::map_chr(i, "body")
  ) |>
    dplyr::mutate(
      date = stringr::str_extract(.data$title, "\\d{4}-\\d{2}-\\d{2}")
    )

  if (is.character(which) && which %in% c("last", "next")) {
    if (which == "last") {
      d <- dplyr::arrange(d, dplyr::desc(.data$title))
    } else if (which == "next") {
      d <- dplyr::filter(d, lubridate::ymd(.data$date) >= Sys.Date()) |>
        dplyr::arrange(.data$date)
    }
    d <- dplyr::slice(d, 1)
  } else {
    # Assume date
    d <- dplyr::filter(d, stringr::str_detect(.data$title, .env$which))
  }

  if (nrow(d) != 1) {
    if (nrow(d) == 0) {
      cli::cli_abort("No details found")
    }
    cli::cli_abort(c(
      "Multiple event details selected:",
      rlang::set_names(d$title, "*")
    ))
  }

  dplyr::mutate(
    d,
    tz = stringr::str_extract(
      .data$body,
      glue::glue_collapse(cw_tz()$tz_nice, sep = "|")
    ),
    theme = stringr::str_subset(
      stringr::str_split(.data$body, "\n", simplify = TRUE),
      "Theme"
    ),
    theme = stringr::str_remove(.data$theme, "\\*\\*Theme\\*\\*: "),
    cohost = stringr::str_subset(
      stringr::str_split(.data$body, "\n", simplify = TRUE),
      "\\*\\*Co-host"
    ),
    cohost = stringr::str_remove(.data$cohost, "\\*\\*Co-host\\*\\*: ")
  )
}


#' Create draft message for checking in with Cohosts
#'
#' The week before, prepare the slides and coworking document, then use this
#' draft text to invite the cohost(s) to review via Slack or Email.
#'
#' @param which Character/Date. "next" to fetch details on the next coworking
#'   session, "last" to fetch details on the last scheduled (in future)
#'   coworking session, or a Date fetch details for a specific coworking
#'   session.
#' @param names Character. Names of cohost if overriding those in the event listing.
#' @inheritParams common_docs
#'
#' @export
cw_checkin <- function(which = "next", names = NULL, print = FALSE) {
  if (is.null(which)) {
    cw <- cw_details()
  } else {
    cw <- cw_details(which)
  }

  if (is.null(names)) {
    names <- stringr::str_extract(cw$cohost, "^[^ ]+")
  }

  date_nice <- cw_times(cw)$date_nice
  slides_link <- cw_slides_link()
  notes_link <- cw_docs_link()

  body <- glue::glue(template("cw_checkin"))
  copy(body, "Checkin message", print = print)
}

#' Create draft message for checking in with Cohosts about the Event review
#'
#' When an event has been drafted use this
#' draft text to invite the cohost(s) to review via Slack or Email.
#'
#' @param which Character/Date. "next" to fetch details on the next coworking
#'   session, "last" to fetch details on the last scheduled (in future)
#'   coworking session, or a Date fetch details for a specific coworking
#'   session.
#' @param names Character. Names of cohost if overriding those in the event listing.
#' @param print Logical. Whether to print the copied text to the console.
#'
#' @export
#' @examplesIf interactive()
#' cw_checkin_event("2026-04-07")

cw_checkin_event <- function(which = "next", names = NULL, print = FALSE) {
  if (is.null(which)) {
    cw <- cw_details()
  } else {
    cw <- cw_details(which)
  }

  if (is.null(names)) {
    author <- cw$cohost
    names <- stringr::str_extract(cw$cohost, "^[^ ]+")
  } else {
    author <- names
  }

  author <- stringr::str_to_lower(author) |>
    stringr::str_replace_all(" ", "-")

  event_ref <- glue::glue("coworking-{format(as.Date(cw$date), '%Y-%m')}")

  pr <- prs_list(event_ref)

  link_event <- glue::glue(
    "https://deploy-preview-{pr$number}--ropensci.netlify.app/events/{event_ref}"
  )
  link_author <- glue::glue(
    "https://deploy-preview-{pr$number}--ropensci.netlify.app/authors/{author}/"
  )
  link_pr <- pr$html_url
  body <- glue::glue(template("cw_checkin_event"))
  copy(body, "Checkin message", print = print)
}

#' Work with Coworking timezones
#'
#' Transform or return coworking timezones.
#'
#' @param tz Character. Timezone to switch the display type of. If NULL, return
#'   all timezones.
#'
#' @returns Character of the opposite timezone display type, or a vector of all
#'   timezones.
#'
#' @noRd
#'
#' @examples
#' cw_tz()
#' cw_tz("Americas Pacific")
#' cw_tz("America/Los_Angeles")
#' cw_tz("Europe Central")
#' cw_tz("European Central")

cw_tz <- function(tz = NULL) {
  if (is.null(tz)) {
    return({
      data.frame(
        tz = c(
          "America/Los_Angeles",
          "Australia/Perth",
          "Europe/Paris",
          "Europe/Paris"
        ),
        time = c(9, 9, 14, 14),
        tz_nice = c(
          "Americas Pacific",
          "Australia Western",
          "Europe Central",
          "European Central"
        )
      )
    })
  }

  dplyr::recode_values(
    tz,
    "Americas Pacific" ~ "America/Los_Angeles",
    "America/Vancouver" ~ "Americas Pacific",
    "America/Los_Angeles" ~ "Americas Pacific",
    "Europe Central" ~ "Europe/Paris",
    "European Central" ~ "Europe/Paris",
    "Europe/Paris" ~ "Europe Central",
    "Australia Western" ~ "Australia/Perth",
    "Australia/Perth" ~ "Australia Western"
  )
}

#' Get link to Coworking docs
#'
#' Creates the coworking doc if it doesn't exist and returns a link either way.
#' Optionally creates PR adds link to event page.
#'
#' @param which Character/Date. "next" to fetch details on the next coworking
#'   session, "last" to fetch details on the last scheduled (in future)
#'   coworking session, or a Date fetch details for a specific coworking
#'   session.
#' @param open_sites Logical. Open websites with relevant details?
#' @param add Logical. Whether to initialize a PR and add the link to the events
#' file.
#'
#' @returns Google Docs link
#' @export
cw_docs_link <- function(which = "next", open_sites = TRUE, add = FALSE) {
  deets <- promoutils::cw_details(which = which)
  name <- glue::glue_data(
    deets,
    "Coworking - {format(as.Date(date), '%Y-%m')} - {theme}"
  )
  d <- format(as.Date(deets$date), "%Y-%m")
  cw <- paste0("coworking-", d)
  link <- googledrive::drive_ls(
    "co-working",
    pattern = paste0("Coworking - ", d)
  )

  if (nrow(link) == 0) {
    link <- googledrive::drive_cp(
      googledrive::drive_ls("co-working", pattern = "Coworking - XXXX"),
      name = name
    ) |>
      googledrive::drive_link()
  }
  link <- googledrive::drive_link(link)

  utils::browseURL(paste0("https://ropensci.org/events/", cw))
  utils::browseURL(link)

  # Add to event page
  if (add) {
    # Check if already done
    f <- list.files(
      "content/events",
      paste0(deets$date, "-coworking"),
      full.names = TRUE
    )
    x <- readLines(f)

    if (!any(stringr::str_detect(x, "notes: "))) {
      rlang::check_installed("usethis")
      # Create PR
      if (!paste0(cw, "-update") %in% gert::git_branch_list()$name) {
        usethis::pr_init(paste0(cw, "-update"))
      } else if (paste0(cw, "-update") != gert::git_branch()) {
        usethis::pr_resume(paste0(cw, "-update"))
      }

      # Get file contents for this branch
      f <- list.files(
        "content/events",
        paste0(deets$date, "-coworking"),
        full.names = TRUE
      )
      x <- readLines(f)

      if (!any(stringr::str_detect(x, "notes: "))) {
        # Add notes
        n <- stringr::str_which(x, "coworking: true")
        x2 <- c(x[1:n], paste0("notes: ", link), x[(n + 1):length(x)])
        writeLines(x2, f)
      } else {
        # Already done, alert
        cli::cli_alert_info("Coworking notes already added")
      }
    } else {
      # Already done, alert
      cli::cli_alert_info("Coworking notes already added")
    }
  }

  if (add) invisible(f) else invisible(link)
}

#' Open and fetch link to coworking slides
#'
#' @param open_site Logical. Open slides in browser?
#'
#' @returns Link to slides
#' @export
cw_slides_link <- function(open_site = TRUE) {
  slides_link <- "https://docs.google.com/presentation/d/1e53SC_nrBHKBbqegzL3q-89TUJp2SV0T8c2x4q8eQjk/edit?usp=sharing"
  utils::browseURL(slides_link)
  invisible(slides_link)
}


#' Create a text based todo list for Coworking tasks
#'
#' This list can be copy/pasted into todo software to keep track of dated
#' reminders for arranging coworking events.
#'
#' @param start Start date for coworking tasks. `NULL` by default to do Jan-Dec
#' for the next year.
#' @param end End date for coworking tasks. `NULL` by default to do Jan-Dec for
#' the next year.
#'
#' @returns Text TO-DO list
#'
#' @export
#' @examples
#' cw_todos_list()
cw_todos_list <- function(start = NULL, end = NULL) {
  start <- start %||% lubridate::ceiling_date(Sys.Date(), unit = "year")
  end <- end %||%
    lubridate::ceiling_date(start, unit = "year") -
    lubridate::days(1)
  dts <- seq(start, end, by = "1 month") - lubridate::days(1)

  m <- month.name

  todos <- purrr::map(dts, \(x) {
    m <- format(x + lubridate::days(1), "%b")

    d <- next_date(x - lubridate::weeks(14), which = "Mon", n = 1)
    t1 <- glue::glue("- Next Host - ({m}) -{d}")

    d <- next_date(x) - lubridate::weeks(2) - lubridate::days(1)
    t2 <- glue::glue("- Social posts & Sister Slack msgs - ({m}) -{d}")

    d <- next_date(x) - lubridate::weeks(1) - lubridate::days(1)
    t3 <- glue::glue("- Check In - ({m}) -{d}")

    d <- next_date(x) - lubridate::days(1)
    t4 <- glue::glue("- Final Checks and Run - ({m}) -{d}")
    t5 <- glue::glue("- Wrap Up - ({m}) -{d}")

    c(t1, t2, t3, t4, t5)
  }) |>
    unlist() |>
    glue::glue_collapse(sep = "\n") |>
    cat()
}
