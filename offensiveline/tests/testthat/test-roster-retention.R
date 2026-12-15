library(dplyr)

mock_p3   <- readRDS(test_path("fixtures", "players_w3.rds"))
mock_full <- readRDS(test_path("fixtures", "players_full.rds"))
mock_full <- mock_full[complete.cases(mock_full$matchup_id), ]

# ── Synthetic helper for deterministic unit tests ────────────────────────────

make_players_df <- function() {
  tibble::tibble(
    week       = c(1L, 1L, 1L,  2L, 2L, 2L,  3L, 3L, 3L),
    manager_id = c(1L, 1L, 1L,  1L, 1L, 1L,  1L, 1L, 1L),
    team_name  = rep("Alpha", 9),
    players    = c("101", "102", "103",
                   "101", "104", "105",
                   "101", "102", "105"),
    full_name  = c("Keep Guy", "Boomerang Guy", "Dropped Guy",
                   "Keep Guy", "Waiver A", "Waiver B",
                   "Keep Guy", "Boomerang Guy", "Waiver B"),
    position   = c("QB", "WR", "RB",
                   "QB", "RB", "WR",
                   "QB", "WR", "WR"),
    points     = c(20, 10, 5,
                   25, 15, 10,
                   30, 12, 8),
    # Starters:
    # W1: 101 (20), 102 (10) [103 on bench = 5]
    # W2: 101 (25), 104 (15) [105 on bench = 10]
    # W3: 101 (30), 102 (12) [105 on bench = 8]
    # Total starter pts = 20+10+25+15+30+12 = 112
    # Original (101, 102, 103) starter pts = 20+10+25+30+12 = 97 (86.6%)
    starter_id = c(1L, 1L, NA_integer_,
                   1L, 1L, NA_integer_,
                   1L, 1L, NA_integer_)
  )
}

test_that("compare_rosters detects continuous, boomerang, and starter-only pts pct", {
  df  <- make_players_df()
  res <- compare_rosters(df, from = 1L, to = 3L)

  expect_equal(nrow(res), 1L)
  expect_equal(res$from_label, "week_1")
  expect_equal(res$to_week, 3L)
  expect_equal(res$original_count, 3L)
  expect_equal(res$retained_count, 2L)
  expect_equal(res$continuous_count, 1L)
  expect_equal(res$boomerang_count, 1L)
  expect_equal(res$retention_pct, round(2 / 3 * 100, 1))

  # Starter-only points: 97 / 112 = 86.6%
  expect_equal(res$original_pts, 97)
  expect_equal(res$total_pts, 112)
  expect_equal(res$original_pts_pct, round(97 / 112 * 100, 1))

  rp <- res$retained_players[[1]]
  expect_equal(nrow(rp), 2L)
  expect_equal(rp$status[rp$player_id == "101"], "continuous")
  expect_equal(rp$weeks_rostered[rp$player_id == "101"], 3L)
  expect_equal(rp$starter_points[rp$player_id == "101"], 75)
  expect_equal(rp$status[rp$player_id == "102"], "boomerang")
  expect_equal(rp$weeks_rostered[rp$player_id == "102"], 2L)
  expect_equal(rp$starter_points[rp$player_id == "102"], 22)
})

test_that("compare_rosters supports from = 'draft' including pre-week-1 drops", {
  df <- make_players_df()
  draft <- tibble::tibble(
    roster_id = c(1L, 1L, 1L, 1L),
    player_id = c("101", "102", "103", "999"), # 999 dropped before Week 1
    position  = c("QB", "WR", "RB", "TE")
  )

  res <- compare_rosters(df, from = "draft", to = 3L, draft_picks = draft)
  expect_equal(res$from_label, "draft")
  expect_equal(res$original_count, 4L)
  expect_equal(res$retained_count, 2L)
  expect_equal(res$retention_pct, 50.0)
  expect_equal(res$original_pts, 97)
  expect_equal(res$total_pts, 112)
})

test_that("compare_rosters validates invalid arguments", {
  df <- make_players_df()
  expect_error(compare_rosters(df, from = "draft"), "draft_picks")
  expect_error(compare_rosters(df, from = 3L, to = 1L), "greater than or equal")
  expect_error(compare_rosters(df, from = 0L, to = 3L), "positive integer")
  expect_error(compare_rosters(df, from = 1L, to = "invalid"), "NULL, 'playoffs'")
})

test_that("compare_rosters works across fixture weeks and to = 'playoffs'", {
  res_w3 <- compare_rosters(mock_p3, from = 1L, to = 3L)
  expect_equal(nrow(res_w3), length(unique(mock_p3$manager_id)))
  expect_true(all(res_w3$retained_count <= res_w3$original_count))
  expect_true(all(res_w3$continuous_count + res_w3$boomerang_count == res_w3$retained_count))
  expect_true(all(res_w3$retention_pct >= 0 & res_w3$retention_pct <= 100))
  expect_true(all(res_w3$original_pts_pct >= 0 & res_w3$original_pts_pct <= 100))

  res_playoffs <- compare_rosters(mock_full, from = 1L, to = "playoffs")
  expect_equal(nrow(res_playoffs), length(unique(mock_full$manager_id)))
  expect_true(all(res_playoffs$to_week >= 14L))
})

test_that("roster_retention_to_json returns valid JSON with retained_players array", {
  json_str <- roster_retention_to_json(mock_p3, from = 1L, to = 3L)
  parsed   <- jsonlite::fromJSON(json_str)
  expect_true(is.data.frame(parsed))
  expect_equal(nrow(parsed), length(unique(mock_p3$manager_id)))
  expect_true(all(c(
    "manager_id", "team_name", "original_count", "retained_count",
    "continuous_count", "boomerang_count", "retention_pct",
    "retention_pct_color", "original_pts_pct", "original_pts_pct_color",
    "retained_players"
  ) %in% names(parsed)))
})
