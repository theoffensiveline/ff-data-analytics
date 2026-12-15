#' Build a Sleeper player or NFL defense photo URL
#'
#' @param player_id character vector of Sleeper player IDs
#' @return character vector of image URLs
#' @noRd
build_player_photo_url <- function(player_id) {
  dplyr::if_else(
    grepl("^[0-9]+$", player_id),
    paste0("https://sleepercdn.com/content/nfl/players/", player_id, ".jpg"),
    paste0("https://sleepercdn.com/images/team_logos/nfl/", tolower(player_id), ".png")
  )
}


#' Compare Team Rosters Between Two Points in a Season
#'
#' Compares each manager's baseline roster (from the draft or any week \code{1..N})
#' against their roster at a later week (or each team's final active week when
#' \code{to = "playoffs"}). Computes retention counts, continuous vs. boomerang
#' players, retention percentage, and the share of starter points scored by
#' original roster players across the comparison window.
#'
#' @param all_players player-level data from \code{get_all_matchups_data()} with
#'   columns \code{week}, \code{manager_id}, \code{team_name}, \code{players},
#'   \code{points}, \code{full_name}, \code{position}, and \code{starter_id}
#' @param from baseline point to compare from: \code{"draft"} or a positive
#'   integer week number (default \code{1L})
#' @param to target point to compare to: a positive integer week number
#'   (\code{>= from}), \code{"playoffs"} (each manager's final active week in
#'   \code{all_players}), or \code{NULL} (defaults to \code{max(all_players$week)})
#' @param draft_picks optional data frame of draft picks (e.g. from
#'   \code{sleeperapi::get_draft_picks()}), required when \code{from = "draft"}.
#'   Must contain \code{player_id} and either \code{roster_id} or \code{manager_id}
#' @param sleeper_players optional data frame with \code{player_id},
#'   \code{full_name}, and optionally \code{position} used as a fallback for
#'   drafted players who never appeared in a matchup week
#'
#' @return a tibble with one row per manager containing retention metrics,
#'   color-scale columns, and a list-column \code{retained_players} of
#'   per-player details
#' @export
compare_rosters <- function(all_players,
                            from = 1L,
                            to = NULL,
                            draft_picks = NULL,
                            sleeper_players = NULL) {
  # ── Validate `from` ──────────────────────────────────────────────────────
  is_draft <- is.character(from) && length(from) == 1L && tolower(from) == "draft"
  if (is_draft) {
    if (is.null(draft_picks)) {
      stop("`draft_picks` must be provided when `from = 'draft'`.")
    }
    start_week <- 1L
    from_label <- "draft"
  } else if (is.numeric(from) && length(from) == 1L && !is.na(from) &&
             from >= 1 && from == as.integer(from)) {
    start_week <- as.integer(from)
    from_label <- paste0("week_", start_week)
  } else {
    stop("`from` must be 'draft' or a positive integer week number.")
  }

  # ── Validate `to` ────────────────────────────────────────────────────────
  if (is.null(to)) {
    to_mode     <- "week"
    target_week <- as.integer(max(all_players$week, na.rm = TRUE))
  } else if (is.character(to) && length(to) == 1L && tolower(to) == "playoffs") {
    to_mode     <- "playoffs"
    target_week <- NA_integer_
  } else if (is.numeric(to) && length(to) == 1L && !is.na(to) &&
             to >= 1 && to == as.integer(to)) {
    to_mode     <- "week"
    target_week <- as.integer(to)
  } else {
    stop("`to` must be NULL, 'playoffs', or a positive integer week number.")
  }

  if (to_mode == "week" && target_week < start_week) {
    stop("`to` week must be greater than or equal to `from` week.")
  }

  # ── Normalize inputs ─────────────────────────────────────────────────────
  players_df <- all_players %>%
    dplyr::mutate(
      players    = as.character(players),
      manager_id = as.integer(manager_id),
      week       = as.integer(week)
    )

  team_lookup <- players_df %>%
    dplyr::arrange(week) %>%
    dplyr::group_by(manager_id) %>%
    dplyr::summarise(team_name = dplyr::last(team_name), .groups = "drop")

  # Player metadata lookup (full_name, position)
  meta_from_matchups <- players_df %>%
    dplyr::select(player_id = players, full_name, position) %>%
    dplyr::filter(!is.na(player_id)) %>%
    dplyr::distinct(player_id, .keep_all = TRUE)

  player_meta <- meta_from_matchups
  if (!is.null(sleeper_players)) {
    sp <- sleeper_players %>%
      dplyr::mutate(player_id = as.character(player_id))
    if (!"position" %in% names(sp)) {
      sp$position <- NA_character_
    }
    sp <- sp %>%
      dplyr::select(player_id, full_name_sp = full_name, position_sp = position) %>%
      dplyr::distinct(player_id, .keep_all = TRUE)

    player_meta <- dplyr::full_join(player_meta, sp, by = "player_id") %>%
      dplyr::mutate(
        full_name = dplyr::coalesce(as.character(full_name), as.character(full_name_sp)),
        position  = dplyr::coalesce(as.character(position),  as.character(position_sp))
      ) %>%
      dplyr::select(player_id, full_name, position)
  }

  # ── Build baseline roster ────────────────────────────────────────────────
  if (is_draft) {
    dp <- draft_picks
    if ("roster_id" %in% names(dp) && !"manager_id" %in% names(dp)) {
      dp$manager_id <- dp$roster_id
    }
    if (!all(c("manager_id", "player_id") %in% names(dp))) {
      stop("`draft_picks` must contain `player_id` and either `roster_id` or `manager_id`.")
    }
    if ("position" %in% names(dp)) {
      dp_meta <- dp %>%
        dplyr::transmute(
          player_id   = as.character(player_id),
          position_dp = as.character(position)
        ) %>%
        dplyr::distinct(player_id, .keep_all = TRUE)

      player_meta <- dplyr::full_join(player_meta, dp_meta, by = "player_id") %>%
        dplyr::mutate(position = dplyr::coalesce(as.character(position), position_dp)) %>%
        dplyr::select(player_id, full_name, position)
    }

    baseline <- dp %>%
      dplyr::transmute(
        manager_id = as.integer(manager_id),
        player_id  = as.character(player_id)
      ) %>%
      dplyr::filter(!is.na(manager_id), !is.na(player_id)) %>%
      dplyr::distinct(manager_id, player_id)
  } else {
    baseline <- players_df %>%
      dplyr::filter(week == start_week) %>%
      dplyr::transmute(
        manager_id = manager_id,
        player_id  = players
      ) %>%
      dplyr::filter(!is.na(manager_id), !is.na(player_id)) %>%
      dplyr::distinct(manager_id, player_id)
  }

  # Final metadata fallback: player_id as full_name when missing
  player_meta <- player_meta %>%
    dplyr::mutate(full_name = dplyr::coalesce(full_name, player_id))

  # ── Resolve target week per manager ──────────────────────────────────────
  managers <- sort(unique(baseline$manager_id))
  rows <- lapply(managers, function(m) {
    m_all <- players_df %>% dplyr::filter(manager_id == m)
    if (nrow(m_all) == 0L) {
      return(NULL)
    }

    m_to_week <- if (to_mode == "playoffs") {
      max(m_all$week, na.rm = TRUE)
    } else {
      target_week
    }

    # Skip managers who do not have a roster recorded at m_to_week
    m_target <- m_all %>% dplyr::filter(week == m_to_week)
    if (nrow(m_target) == 0L) {
      return(NULL)
    }

    m_span <- m_all %>%
      dplyr::filter(week >= start_week, week <= m_to_week)

    expected_weeks <- sort(unique(m_span$week))
    n_expected     <- length(expected_weeks)

    base_ids     <- baseline$player_id[baseline$manager_id == m]
    target_ids   <- unique(m_target$players)
    retained_ids <- intersect(base_ids, target_ids)

    # Per-player details for retained players
    if (length(retained_ids) > 0L) {
      retained_tbl <- lapply(retained_ids, function(pid) {
        p_rows      <- m_span %>% dplyr::filter(players == pid)
        wks_on      <- length(unique(p_rows$week))
        p_starters  <- p_rows %>% dplyr::filter(!is.na(starter_id))
        status_val  <- if (wks_on == n_expected) "continuous" else "boomerang"

        tibble::tibble(
          player_id      = pid,
          status         = status_val,
          weeks_rostered = as.integer(wks_on),
          games_started  = as.integer(nrow(p_starters)),
          starter_points = round(sum(p_starters$points, na.rm = TRUE), 2),
          player_photo   = build_player_photo_url(pid)
        )
      }) %>%
        dplyr::bind_rows() %>%
        dplyr::left_join(player_meta, by = "player_id") %>%
        dplyr::mutate(full_name = dplyr::coalesce(full_name, player_id)) %>%
        dplyr::select(
          player_id,
          full_name,
          position,
          status,
          weeks_rostered,
          games_started,
          starter_points,
          player_photo
        ) %>%
        dplyr::arrange(dplyr::desc(starter_points), full_name)
    } else {
      retained_tbl <- tibble::tibble(
        player_id      = character(),
        full_name      = character(),
        position       = character(),
        status         = character(),
        weeks_rostered = integer(),
        games_started  = integer(),
        starter_points = numeric(),
        player_photo   = character()
      )
    }

    original_count   <- length(base_ids)
    retained_count   <- nrow(retained_tbl)
    continuous_count <- sum(retained_tbl$status == "continuous")
    boomerang_count  <- sum(retained_tbl$status == "boomerang")
    retention_pct    <- if (original_count > 0L) {
      round(retained_count / original_count * 100, 1)
    } else {
      0
    }

    # Aggregate starter points share from baseline roster across the span
    starters_span <- m_span %>% dplyr::filter(!is.na(starter_id))
    total_pts     <- round(sum(starters_span$points, na.rm = TRUE), 2)
    original_pts  <- round(
      sum(starters_span$points[starters_span$players %in% base_ids], na.rm = TRUE),
      2
    )
    original_pts_pct <- if (total_pts > 0) {
      round(original_pts / total_pts * 100, 1)
    } else {
      0
    }

    t_name <- team_lookup$team_name[team_lookup$manager_id == m]
    if (length(t_name) == 0L) t_name <- NA_character_

    tibble::tibble(
      manager_id       = as.integer(m),
      team_name        = as.character(t_name[1]),
      from_label       = from_label,
      to_week          = as.integer(m_to_week),
      original_count   = as.integer(original_count),
      retained_count   = as.integer(retained_count),
      continuous_count = as.integer(continuous_count),
      boomerang_count  = as.integer(boomerang_count),
      retention_pct    = retention_pct,
      original_pts     = original_pts,
      total_pts        = total_pts,
      original_pts_pct = original_pts_pct,
      retained_players = list(retained_tbl)
    )
  })

  result <- dplyr::bind_rows(rows)

  if (nrow(result) == 0L) {
    return(tibble::tibble(
      manager_id             = integer(),
      team_name              = character(),
      from_label             = character(),
      to_week                = integer(),
      original_count         = integer(),
      retained_count         = integer(),
      continuous_count       = integer(),
      boomerang_count        = integer(),
      retention_pct          = numeric(),
      retention_pct_color    = character(),
      original_pts           = numeric(),
      total_pts              = numeric(),
      original_pts_pct       = numeric(),
      original_pts_pct_color = character(),
      retained_players       = list()
    ))
  }

  result %>%
    dplyr::mutate(
      retention_pct_color = spec_color2_scale(
        retention_pct,
        scale_from = c(min(retention_pct), max(retention_pct)),
        direction  = 1
      ),
      original_pts_pct_color = spec_color2_scale(
        original_pts_pct,
        scale_from = c(min(original_pts_pct), max(original_pts_pct)),
        direction  = 1
      )
    ) %>%
    dplyr::select(
      manager_id,
      team_name,
      from_label,
      to_week,
      original_count,
      retained_count,
      continuous_count,
      boomerang_count,
      retention_pct,
      retention_pct_color,
      original_pts,
      total_pts,
      original_pts_pct,
      original_pts_pct_color,
      retained_players
    ) %>%
    dplyr::arrange(dplyr::desc(retention_pct), dplyr::desc(original_pts_pct), team_name)
}
