if (!exists("assert_td_schema")) source("R/touchdown_registry.R")
## De-vig support, added 2026-10-11 (external audit, Priority 3/4 -- approved
## production change, scoped to adding consensus_probability_devig in
## build_td_prop_board() below). Reuses the validated Shin-method/hold-by-
## band functions from R/td_devig_methods.R as-is -- that file is the source
## of truth for the de-vig math itself and is not reimplemented here.
if (!exists("td_devig_one_sided")) source("R/td_devig_methods.R")

normalize_prop_player_name <- function(x) {
  x <- iconv(as.character(x), from = "", to = "ASCII//TRANSLIT")
  x <- tolower(trimws(x))
  x <- gsub("\\b(jr|sr|ii|iii|iv)\\.?$", "", x)
  gsub("[^a-z0-9]", "", x)
}

td_lagged_roll <- function(x, window) {
  slider::slide_dbl(
    dplyr::lag(as.numeric(x)),
    safe_mean,
    .before = window - 1L,
    .complete = FALSE
  )
}

build_td_game_context <- function(schedules, rotowire, seasons = 2021:2025) {
  games <- schedules |>
    dplyr::filter(
      .data$season %in% seasons,
      .data$game_type == "REG"
    ) |>
    dplyr::transmute(
      game_id = .data$game_id,
      season = as.integer(.data$season),
      week = as.integer(.data$week),
      game_date = as.Date(.data$gameday),
      home_team = normalize_team(.data$home_team),
      away_team = normalize_team(.data$away_team),
      schedule_total = as.numeric(.data$total_line),
      # nflverse spread_line is POSITIVE when home is favored; RotoWire's
      # home_line is NEGATIVE. Convert before the coalesce below (see the
      # convention block in R/utilities.R). Before 2026-11-23 this was
      # coalesced raw, flipping the favorite on every game RotoWire lacked.
      schedule_home_line = nflverse_spread_to_home_line(.data$spread_line),
      schedule_temperature = as.numeric(.data$temp),
      schedule_wind = as.numeric(.data$wind),
      schedule_roof = tolower(as.character(.data$roof)),
      schedule_surface = as.character(.data$surface)
    ) |>
    join_odds(rotowire)
  if (all(c("home_moneyline", "away_moneyline") %in% names(schedules))) {
    ml <- schedules[match(games$game_id, schedules$game_id), ]
    check_nflverse_spread_sign(
      games$schedule_home_line, ml$home_moneyline, ml$away_moneyline,
      games$game_id, label = "build_td_game_context (nflverse spread vs moneyline)"
    )
  }
  check_home_line_sources(
    games$home_line, games$schedule_home_line, games$game_id,
    label = "build_td_game_context (RotoWire vs nflverse)"
  )
  games <- games |>
    dplyr::mutate(
      total_line = dplyr::coalesce(.data$total_line, .data$schedule_total),
      home_line = dplyr::coalesce(.data$home_line, .data$schedule_home_line),
      surface = dplyr::coalesce(.data$surface, .data$schedule_surface),
      is_dome = as.integer(
        .data$surface == "Dome" |
          .data$schedule_roof %in% c("dome", "closed")
      ),
      temperature = dplyr::if_else(
        .data$is_dome == 1L,
        70,
        dplyr::coalesce(.data$temperature, .data$schedule_temperature)
      ),
      wind_speed = dplyr::if_else(
        .data$is_dome == 1L,
        0,
        dplyr::coalesce(.data$wind_speed, .data$schedule_wind)
      ),
      precip_probability = dplyr::if_else(
        .data$is_dome == 1L,
        0,
        .data$precip_probability
      ),
      weather_text = tolower(paste(
        dplyr::coalesce(.data$weather, ""),
        dplyr::coalesce(.data$precip_type, "")
      )),
      rain_flag = as.integer(stringr::str_detect(
        .data$weather_text,
        "rain|shower|storm"
      )),
      snow_flag = as.integer(stringr::str_detect(
        .data$weather_text,
        "snow|sleet|flurr"
      )),
      grass_flag = as.integer(.data$surface == "Grass"),
      turf_flag = as.integer(.data$surface == "Turf"),
      cold_index = pmax(0, 40 - .data$temperature) / 40,
      high_wind_index = pmax(0, .data$wind_speed - 12) / 10
    ) |>
    dplyr::select(
      "game_id", "season", "week", "game_date",
      "home_team", "away_team", "total_line", "home_line",
      "temperature", "wind_speed", "precip_probability",
      "is_dome", "grass_flag", "turf_flag", "rain_flag", "snow_flag",
      "cold_index", "high_wind_index"
    )

  games
}

prepare_td_player_weeks <- function(player_stats, game_context) {
  measures <- c(
    "carries", "targets", "receptions", "rushing_yards", "receiving_yards",
    "rushing_tds", "receiving_tds", "rushing_first_downs",
    "receiving_first_downs", "target_share", "air_yards_share", "wopr"
  )

  players <- player_stats |>
    dplyr::filter(
      .data$season_type == "REG",
      .data$position %in% c("QB", "RB", "FB", "WR", "TE")
    ) |>
    dplyr::mutate(
      position = dplyr::if_else(.data$position == "FB", "RB", .data$position),
      team = normalize_team(.data$team),
      opponent_team = normalize_team(.data$opponent_team),
      dplyr::across(dplyr::all_of(measures), ~ dplyr::coalesce(as.numeric(.x), 0)),
      touches = .data$carries + .data$targets,
      anytime_td = as.integer(.data$rushing_tds + .data$receiving_tds > 0)
    )

  team_totals <- players |>
    dplyr::group_by(.data$game_id, .data$team) |>
    dplyr::summarise(
      team_carries = sum(.data$carries, na.rm = TRUE),
      team_targets = sum(.data$targets, na.rm = TRUE),
      team_offensive_tds = sum(
        .data$rushing_tds + .data$receiving_tds,
        na.rm = TRUE
      ),
      .groups = "drop"
    )

  players <- players |>
    dplyr::left_join(team_totals, by = c("game_id", "team")) |>
    dplyr::mutate(
      carry_share = dplyr::if_else(
        .data$team_carries > 0,
        .data$carries / .data$team_carries,
        0
      ),
      computed_target_share = dplyr::if_else(
        .data$team_targets > 0,
        .data$targets / .data$team_targets,
        0
      ),
      target_share = dplyr::if_else(
        is.finite(.data$target_share),
        .data$target_share,
        .data$computed_target_share
      ),
      team_td_share = dplyr::if_else(
        .data$team_offensive_tds > 0,
        (.data$rushing_tds + .data$receiving_tds) /
          .data$team_offensive_tds,
        0
      )
    ) |>
    dplyr::left_join(
      dplyr::select(game_context, "game_id", "game_date"),
      by = "game_id"
    )

  # Redzone/xTD (player side) and carryover-staleness features, both computed
  # from lagged history only, both required before the rolling loop below so
  # their _r3/_r5 versions get generated the same way every other rolling
  # feature does. See R/touchdown_registry.R.
  players <- players |>
    join_td_redzone_features() |>
    add_td_carryover_flags()

  ## Snap share (scripts/86). Every other usage measure in this model is
  ## OUTCOME-derived - carries, targets, red-zone touches - so a player only
  ## registers once the ball reaches him. Snap share says whether he is on the
  ## field, which for an anytime-TD question is the prerequisite: you cannot
  ## score from the bench, and a back promoted to the goal-line role plays those
  ## snaps before the touchdowns show up in his rolling averages.
  ##
  ## Added here for the same measured reason it worked on the fantasy side,
  ## where it moved WR from losing to DK salary (R2 0.3283 vs 0.3321) to beating
  ## it (0.3335), and helped every rotational position while doing nothing for
  ## QB. Rolled by the existing td_lagged_roll() below, so the same-game value
  ## never becomes a feature.
  snap_path <- "data/processed/nfl_snap_features.rds"
  if (file.exists(snap_path)) {
    snaps <- readRDS(snap_path)
    n_before_snap <- nrow(players)
    players <- players |>
      dplyr::left_join(snaps, by = c("season", "week", "player_id"))
    if (nrow(players) != n_before_snap) {
      stop("TD snap join changed row count: ", n_before_snap, " -> ",
           nrow(players), ". Duplicate keys in nfl_snap_features.rds.",
           call. = FALSE)
    }
    matched <- mean(!is.na(players$snap_share))
    message(sprintf("TD snap join: %.1f%% of %s player-games matched.",
                    100 * matched, format(nrow(players), big.mark = ",")))
  } else {
    message("No ", snap_path, " (run scripts/86); TD snap features unavailable.")
  }

  rolling_measures <- c(
    "carries", "targets", "receptions", "rushing_yards", "receiving_yards",
    "rushing_tds", "receiving_tds", "rushing_first_downs",
    "receiving_first_downs", "touches", "carry_share", "target_share",
    "air_yards_share", "wopr", "team_td_share",
    td_redzone_rolling_measures()
  )
  rolling_measures <- c(
    rolling_measures,
    intersect(c("snap_share", "offense_snaps"), names(players))
  )

  players <- players |>
    dplyr::arrange(.data$player_id, .data$game_date, .data$game_id) |>
    dplyr::group_by(.data$player_id) |>
    dplyr::mutate(
      prior_games = dplyr::row_number() - 1L,
      career_td_rate = dplyr::if_else(
        .data$prior_games > 0,
        dplyr::lag(cumsum(.data$anytime_td)) / .data$prior_games,
        NA_real_
      )
    )

  ## Same season-boundary fix as prepare_fantasy_player_features() in
  ## fantasy_prop_model.R (2026-09-23): regroup to (player_id, season) for just
  ## the recent-usage rolling windows, so an r3/r5 early in a new season isn't
  ## diluted by the tail of last season (a different team/role for anyone who
  ## moved). prior_games/career_td_rate above stay CAREER-level on purpose.
  players <- players |>
    dplyr::group_by(.data$player_id, .data$season)

  for (window in c(3L, 5L)) {
    players <- players |>
      dplyr::mutate(
        dplyr::across(
          dplyr::all_of(rolling_measures),
          ~ td_lagged_roll(.x, window),
          .names = "{.col}_r{window}"
        )
      )
  }

  players |>
    dplyr::ungroup()
}

add_td_defense_features <- function(players) {
  defense_games <- players |>
    dplyr::group_by(
      .data$game_id, .data$game_date, .data$season,
      defense = .data$opponent_team,
      .data$position
    ) |>
    dplyr::summarise(
      def_carries = sum(.data$carries, na.rm = TRUE),
      def_targets = sum(.data$targets, na.rm = TRUE),
      def_rush_tds = sum(.data$rushing_tds, na.rm = TRUE),
      def_rec_tds = sum(.data$receiving_tds, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::arrange(.data$defense, .data$position, .data$game_date, .data$game_id) |>
    # Same season-boundary fix as above: a defense's r5 recent-form window
    # shouldn't be diluted by last season's personnel/scheme (offseason
    # coordinator changes, free agency, etc.) for the first few weeks of a
    # new season.
    dplyr::group_by(.data$defense, .data$position, .data$season) |>
    dplyr::mutate(
      dplyr::across(
        dplyr::all_of(c(
          "def_carries", "def_targets", "def_rush_tds", "def_rec_tds"
        )),
        ~ td_lagged_roll(.x, 5L),
        .names = "{.col}_r5"
      )
    ) |>
    dplyr::ungroup() |>
    dplyr::select(
      "game_id", "defense", "position",
      dplyr::ends_with("_r5")
    )

  players |>
    dplyr::left_join(
      defense_games,
      by = c(
        "game_id",
        "opponent_team" = "defense",
        "position"
      )
    )
}

build_td_player_features <- function(player_stats, game_context) {
  players <- prepare_td_player_weeks(player_stats, game_context) |>
    add_td_defense_features() |>
    # Opponent redzone/xTD measures, rolled by defense before joining - same
    # place, same pattern as add_td_defense_features() just above. Not routed
    # through prepare_td_player_weeks()'s per-player rolling_measures loop;
    # see R/touchdown_registry.R header for why that would be wrong here.
    roll_td_redzone_defense() |>
    dplyr::left_join(game_context, by = c("game_id", "season", "week", "game_date")) |>
    dplyr::mutate(
      is_home = as.integer(.data$team == .data$home_team),
      # home_line < 0 = home favored; team_spread < 0 = this team favored.
      # Convention documented once in R/utilities.R (spread sign block).
      team_spread = dplyr::if_else(
        .data$is_home == 1L,
        .data$home_line,
        -.data$home_line
      ),
      implied_team_total = dplyr::if_else(
        .data$is_home == 1L,
        .data$total_line / 2 - .data$home_line / 2,
        .data$total_line / 2 + .data$home_line / 2
      ),
      position_qb = as.integer(.data$position == "QB"),
      position_rb = as.integer(.data$position == "RB"),
      position_wr = as.integer(.data$position == "WR"),
      position_te = as.integer(.data$position == "TE"),
      wind_receiving_role = .data$high_wind_index *
        dplyr::coalesce(.data$target_share_r3, 0),
      precip_rushing_role = dplyr::coalesce(.data$precip_probability, 0) /
        100 * dplyr::coalesce(.data$carry_share_r3, 0),
      qb_rush_weather = .data$position_qb *
        dplyr::coalesce(.data$carries_r3, 0) *
        (1 + dplyr::coalesce(.data$precip_probability, 0) / 100),
      favorite_rush_role = as.numeric(.data$team_spread < 0) *
        dplyr::coalesce(.data$carry_share_r3, 0)
    )

  players
}

build_td_prop_board <- function(odds, player_features, player_directory = NULL) {
  priced_by_book <- odds |>
    dplyr::filter(
      .data$outcome == "Yes",
      !stringr::str_detect(.data$player, "D/ST|Defense|Field")
    ) |>
    dplyr::mutate(prop_name_key = normalize_prop_player_name(.data$player)) |>
    dplyr::group_by(
      .data$game_id, .data$season, .data$week,
      .data$player, .data$prop_name_key,
      .data$bookmaker_key, .data$bookmaker
    ) |>
    dplyr::arrange(dplyr::desc(.data$american_odds), .by_group = TRUE) |>
    dplyr::summarise(
      american_odds = dplyr::first(.data$american_odds),
      implied_probability = dplyr::first(.data$implied_probability),
      snapshot_lead_minutes = stats::median(
        .data$snapshot_lead_minutes,
        na.rm = TRUE
      ),
      # Carried through so scripts/90 can refuse to stake a game that has
      # already kicked off - dropped here otherwise, since summarise() keeps
      # only what it's told to.
      scheduled_kickoff = dplyr::first(.data$scheduled_kickoff),
      .groups = "drop"
    )

  roster <- player_features |>
    dplyr::transmute(
      .data$season, .data$game_id, .data$player_id,
      player_display_name = .data$player_display_name,
      .data$position, .data$team,
      roster_name_key = normalize_prop_player_name(.data$player_display_name)
    ) |>
    dplyr::distinct()

  season_roster_base <- roster |>
    dplyr::select(
      .data$season, .data$player_id, .data$player_display_name,
      .data$position, .data$team, .data$roster_name_key
    ) |>
    dplyr::distinct()

  season_roster <- season_roster_base
  if (!is.null(player_directory)) {
    directory_aliases <- player_directory |>
      dplyr::transmute(
        player_id = .data$gsis_id,
        aliases = purrr::pmap(
          list(
            .data$display_name,
            .data$first_name,
            .data$common_first_name,
            .data$football_name,
            .data$last_name,
            .data$short_name
          ),
          function(display, first, common, football, last, short) {
            unique(stats::na.omit(c(
              display,
              paste(first, last),
              paste(common, last),
              paste(football, last),
              short
            )))
          }
        )
      ) |>
      tidyr::unnest_longer(.data$aliases) |>
      dplyr::transmute(
        .data$player_id,
        roster_name_key = normalize_prop_player_name(.data$aliases)
      ) |>
      dplyr::filter(nzchar(.data$roster_name_key)) |>
      dplyr::distinct()

    season_roster <- season_roster_base |>
      dplyr::select(-"roster_name_key") |>
      dplyr::left_join(directory_aliases, by = "player_id") |>
      dplyr::bind_rows(season_roster_base) |>
      dplyr::distinct()
  }

  mapped_by_book <- priced_by_book |>
    dplyr::left_join(
      season_roster,
      by = c(
        "season",
        "prop_name_key" = "roster_name_key"
      ),
      relationship = "many-to-many"
    ) |>
    dplyr::left_join(
      roster |>
        dplyr::transmute(
          .data$game_id,
          .data$player_id,
          current_game_match = TRUE
        ) |>
        dplyr::distinct(),
      by = c("game_id", "player_id")
    ) |>
    dplyr::mutate(
      current_game_match = dplyr::coalesce(.data$current_game_match, FALSE)
    ) |>
    dplyr::arrange(
      .data$game_id, .data$player, .data$bookmaker_key,
      dplyr::desc(.data$current_game_match)
    ) |>
    dplyr::group_by(
      .data$game_id, .data$player, .data$bookmaker_key
    ) |>
    dplyr::slice_head(n = 1L) |>
    dplyr::ungroup()

  matched <- mapped_by_book |>
    dplyr::filter(!is.na(.data$player_id)) |>
    dplyr::arrange(
      .data$game_id, .data$player_id, .data$bookmaker_key,
      dplyr::desc(.data$american_odds)
    ) |>
    dplyr::group_by(
      .data$game_id, .data$player_id, .data$bookmaker_key
    ) |>
    dplyr::slice_head(n = 1L) |>
    dplyr::ungroup() |>
    dplyr::group_by(
      .data$game_id, .data$season, .data$week, .data$player_id
    ) |>
    dplyr::arrange(dplyr::desc(.data$american_odds), .by_group = TRUE) |>
    dplyr::summarise(
      player = dplyr::first(.data$player_display_name),
      prop_name_key = dplyr::first(.data$prop_name_key),
      player_display_name = dplyr::first(.data$player_display_name),
      position = dplyr::first(.data$position),
      team = dplyr::first(.data$team),
      current_game_match = any(.data$current_game_match),
      best_american_odds = dplyr::first(.data$american_odds),
      best_book = dplyr::first(.data$bookmaker),
      best_implied_probability = dplyr::first(.data$implied_probability),
      consensus_probability = stats::median(
        .data$implied_probability,
        na.rm = TRUE
      ),
      books_available = dplyr::n_distinct(.data$bookmaker_key),
      snapshot_lead_minutes = stats::median(
        .data$snapshot_lead_minutes,
        na.rm = TRUE
      ),
      scheduled_kickoff = dplyr::first(.data$scheduled_kickoff),
      .groups = "drop"
    )

  unmatched <- mapped_by_book |>
    dplyr::filter(is.na(.data$player_id)) |>
    dplyr::group_by(
      .data$game_id, .data$season, .data$week,
      .data$player, .data$prop_name_key
    ) |>
    dplyr::arrange(dplyr::desc(.data$american_odds), .by_group = TRUE) |>
    dplyr::summarise(
      player_id = NA_character_,
      player_display_name = NA_character_,
      position = NA_character_,
      team = NA_character_,
      current_game_match = FALSE,
      best_american_odds = dplyr::first(.data$american_odds),
      best_book = dplyr::first(.data$bookmaker),
      best_implied_probability = dplyr::first(.data$implied_probability),
      consensus_probability = stats::median(
        .data$implied_probability,
        na.rm = TRUE
      ),
      books_available = dplyr::n_distinct(.data$bookmaker_key),
      snapshot_lead_minutes = stats::median(
        .data$snapshot_lead_minutes,
        na.rm = TRUE
      ),
      scheduled_kickoff = dplyr::first(.data$scheduled_kickoff),
      .groups = "drop"
    )

  mapped <- dplyr::bind_rows(matched, unmatched)

  ## De-vigged market probability, added 2026-10-11 (external audit,
  ## Priority 3/4). consensus_probability above carries the FULL bookmaker
  ## overround with no vig removal -- measured to over-predict the actual TD
  ## rate in EVERY price band (n-weighted mean |predicted-actual| 0.038,
  ## scripts/142_td_devig_audit.R), 4.4x worse than Shin's method (0.0087),
  ## the best of four de-vig methods compared. This is ADDITIVE, NOT a
  ## replacement: consensus_probability is untouched and still used
  ## everywhere it already was; consensus_probability_devig is a new column,
  ## consumed specifically as fit_market_calibrator()'s market input
  ## (R/touchdown_model.R) -- relative_edge/probability_edge stay on
  ## best_implied_probability throughout (R/touchdown_model.R,
  ## R/touchdown_deploy.R), unaffected by this change.
  ##
  ## Shin's method + the hold-by-band estimate are the exact validated logic
  ## from R/td_devig_methods.R (sourced above) -- not re-derived here. The
  ## hold-by-band table (data/processed/td_devig_hold_table.rds,
  ## scripts/146_build_td_devig_hold_table.R) is a frozen, one-time
  ## calibration estimated from 1,462 genuinely two-sided anytime-TD markets
  ## in the historical odds cache (one book posts both Yes and No) -- a
  ## market-structure constant, not something refit per board build, same
  ## convention as this project's other small fitted artifacts (e.g.
  ## td_drive_concentration_calibrator.rds).
  devig_hold_table <- tryCatch(
    readRDS("data/processed/td_devig_hold_table.rds"),
    error = function(e) NULL
  )
  mapped$consensus_probability_devig <- mapped$consensus_probability
  if (!is.null(devig_hold_table)) {
    devigged <- td_devig_one_sided(
      mapped$consensus_probability, mapped$best_american_odds,
      devig_hold_table, "shin"
    )
    mapped$consensus_probability_devig <- dplyr::coalesce(
      devigged, mapped$consensus_probability
    )
  } else {
    message(
      "data/processed/td_devig_hold_table.rds not found; ",
      "consensus_probability_devig falls back to the raw consensus for this build."
    )
  }

  feature_columns <- setdiff(
    names(player_features),
    c(
      "game_id", "player_id", "season", "week",
      "player_display_name", "position", "team",
      "home_team", "away_team"
    )
  )

  mapped |>
    dplyr::left_join(
      dplyr::select(
        player_features,
        "game_id", "player_id",
        dplyr::all_of(feature_columns)
      ),
      by = c("game_id", "player_id"),
      relationship = "many-to-one"
    )
}
