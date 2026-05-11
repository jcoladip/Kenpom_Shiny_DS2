# ============================================================
# Pomeroy College Basketball Ratings
# ============================================================

# LIBRARIES

library(shiny)
library(bslib)
library(tidyverse)
library(reactable)
library(scales)
library(plotly)


# READ DATA

kenpom <- readRDS("kenpom2.rds")
bracket_filler_2026 <- readr::read_csv(
    "bracket_filler_2026.csv",
    show_col_types = FALSE
)

# CLEAN / PREP DATA

# Keep the columns used throughout the app and make season/seed numeric
kenpom_plot <- kenpom |>
    mutate(
        Season = as.integer(Season),
        seed = suppressWarnings(as.numeric(seed))
    ) |>
    select(
        Season,
        TeamName,
        seed,
        logo,
        
        # Overall / tempo
        Tempo,
        AdjTempo,
        AdjEM,
        PreTourneyTempo,
        PreTourneyAdjTempo,
        PreTourneyAdjEM,
        
        # Offense
        OE,
        AdjOE,
        PreTourneyOE,
        PreTourneyAdjOE,
        eFGPct,
        TOPct,
        ORPct,
        FTRate,
        FG2Pct,
        FG3Pct,
        FTPct,
        FG3Rate,
        ARate,
        FTPointPct,
        `2FGPointPct`,
        `3FGPointPct`,
        BlockPct,
        StlRate,
        
        # Defense
        DE,
        AdjDE,
        PreTourneyDE,
        PreTourneyAdjDE,
        OppeFGPct,
        OppTOPct,
        OppORPct,
        OppFTRate,
        OppFG2Pct,
        OppFG3Pct,
        OppFTPct,
        OppFG3Rate,
        OppARate,
        OppFTPointPct,
        Opp2FGPointPct,
        Opp3FGPointPct,
        OppBlockPct,
        OppStlRate,
        
        # Roster / style
        Size,
        Exp,
        Bench
    ) |>
    filter(
        !is.na(Season),
        !is.na(TeamName)
    )

seasons <- sort(unique(kenpom_plot$Season), decreasing = TRUE)

# Metric labels and variable names used by dropdowns, checkboxes, and summaries
metric_choices <- list(
    "Overall / Tempo" = c(
        "Adjusted Efficiency Margin" = "AdjEM",
        "Tempo" = "Tempo",
        "Adjusted Tempo" = "AdjTempo",
        "Pre-Tourney Adjusted Efficiency Margin" = "PreTourneyAdjEM",
        "Pre-Tourney Tempo" = "PreTourneyTempo",
        "Pre-Tourney Adjusted Tempo" = "PreTourneyAdjTempo"
    ),
    
    "Offense" = c(
        "Offensive Efficiency" = "OE",
        "Adjusted Offensive Efficiency" = "AdjOE",
        "Pre-Tourney Offensive Efficiency" = "PreTourneyOE",
        "Pre-Tourney Adjusted Offensive Efficiency" = "PreTourneyAdjOE",
        "Effective FG%" = "eFGPct",
        "Turnover %" = "TOPct",
        "Offensive Rebound %" = "ORPct",
        "Free Throw Rate" = "FTRate",
        "2PT%" = "FG2Pct",
        "3PT%" = "FG3Pct",
        "FT%" = "FTPct",
        "3PT Attempt Rate" = "FG3Rate",
        "Assist Rate" = "ARate",
        "FT Point Distribution" = "FTPointPct",
        "2PT Point Distribution" = "2FGPointPct",
        "3PT Point Distribution" = "3FGPointPct",
        "Block Rate" = "BlockPct",
        "Steal Rate" = "StlRate"
    ),
    
    "Defense" = c(
        "Defensive Efficiency" = "DE",
        "Adjusted Defensive Efficiency" = "AdjDE",
        "Pre-Tourney Defensive Efficiency" = "PreTourneyDE",
        "Pre-Tourney Adjusted Defensive Efficiency" = "PreTourneyAdjDE",
        "Opponent Effective FG%" = "OppeFGPct",
        "Opponent Turnover %" = "OppTOPct",
        "Opponent Offensive Rebound %" = "OppORPct",
        "Opponent Free Throw Rate" = "OppFTRate",
        "Opponent 2PT%" = "OppFG2Pct",
        "Opponent 3PT%" = "OppFG3Pct",
        "Opponent FT%" = "OppFTPct",
        "Opponent 3PT Attempt Rate" = "OppFG3Rate",
        "Opponent Assist Rate" = "OppARate",
        "Opponent FT Point Distribution" = "OppFTPointPct",
        "Opponent 2PT Point Distribution" = "Opp2FGPointPct",
        "Opponent 3PT Point Distribution" = "Opp3FGPointPct",
        "Opponent Block Rate" = "OppBlockPct",
        "Opponent Steal Rate" = "OppStlRate"
    ),
    
    "Roster / Style" = c(
        "Size" = "Size",
        "Experience" = "Exp",
        "Bench Minutes" = "Bench"
    )
)

viz_category_choices <- c(
    "Overall/Tempo" = "Overall / Tempo",
    "Offense" = "Offense",
    "Defense" = "Defense",
    "Roster/Size" = "Roster / Style"
)

# Roster metrics are not available in the earliest seasons
get_available_viz_category_choices <- function(selected_season) {
    
    choices <- viz_category_choices
    
    if (selected_season >= 2002 && selected_season <= 2006) {
        choices <- choices[choices != "Roster / Style"]
    }
    
    choices
}

# Return only the metrics that exist for the selected season
get_available_metric_choices <- function(selected_season) {
    
    choices <- metric_choices
    
    if (selected_season >= 2002 && selected_season <= 2006) {
        choices[["Roster / Style"]] <- NULL
    }
    
    choices
}

# Convert a variable name into the readable label shown in the app
get_metric_label <- function(metric) {
    
    metric_values <- unlist(metric_choices, use.names = FALSE)
    metric_labels <- unlist(lapply(metric_choices, names), use.names = FALSE)
    
    metric_labels[match(metric, metric_values)]
}


# Metrics where a lower value is better
lower_is_better_metrics <- c(
    "DE",
    "AdjDE",
    "PreTourneyDE",
    "PreTourneyAdjDE",
    "TOPct",
    "OppeFGPct",
    "OppORPct",
    "OppFTRate",
    "OppFG2Pct",
    "OppFG3Pct",
    "OppFTPct",
    "OppFG3Rate",
    "OppARate",
    "OppFTPointPct",
    "Opp2FGPointPct",
    "Opp3FGPointPct",
    "OppBlockPct",
    "OppStlRate"
)

# Pre-tournament metrics are hidden on the Team Summary page
pre_tourney_metrics <- c(
    "PreTourneyTempo",
    "PreTourneyAdjTempo",
    "PreTourneyAdjEM",
    "PreTourneyOE",
    "PreTourneyAdjOE",
    "PreTourneyDE",
    "PreTourneyAdjDE"
)

# Team Summary uses regular season metrics, grouped by category
team_summary_metric_choices <- list(
    "Overall" = metric_choices[["Overall / Tempo"]][
        !metric_choices[["Overall / Tempo"]] %in% pre_tourney_metrics
    ],
    "Offense" = metric_choices[["Offense"]][
        !metric_choices[["Offense"]] %in% pre_tourney_metrics
    ],
    "Defense" = metric_choices[["Defense"]][
        !metric_choices[["Defense"]] %in% pre_tourney_metrics
    ],
    "Size / Experience / Bench" = metric_choices[["Roster / Style"]]
)

# Remove unavailable Team Summary categories for older seasons
get_available_team_summary_choices <- function(selected_season) {
    
    choices <- team_summary_metric_choices
    
    if (selected_season >= 2002 && selected_season <= 2006) {
        choices[["Size / Experience / Bench"]] <- NULL
    }
    
    choices
}

# Convert a team name into the matching logo filename.
make_logo_filename <- function(team_name) {
    team_name |>
        stringr::str_to_lower() |>
        stringr::str_replace_all("[^a-z0-9]+", "_") |>
        stringr::str_replace_all("_+", "_") |>
        stringr::str_remove("^_") |>
        stringr::str_remove("_$") |>
        paste0(".png")
}

# Standard first-round seed matchups for each region
bracket_seed_order <- tibble(
    game = 1:8,
    top_seed = c(1, 8, 5, 4, 6, 3, 7, 2),
    bottom_seed = c(16, 9, 12, 13, 11, 14, 10, 15)
)

# 2026 bracket teams and seeds used on the Bracket Filler page
bracket_2026 <- bracket_filler_2026 |>
    mutate(
        region = stringr::str_trim(region),
        seed = as.integer(seed),
        TeamName = stringr::str_trim(TeamName)
    ) |>
    filter(
        Season == 2026,
        region %in% c("East", "South", "West", "Midwest"),
        !is.na(seed),
        !is.na(TeamName)
    ) |>
    arrange(region, seed)

# Exclude full-season values from the bracket picker so users use pre-tournament data
bracket_excluded_metrics <- c(
    "AdjEM",
    "Tempo",
    "AdjTempo",
    "OE",
    "AdjOE",
    "DE",
    "AdjDE"
)

# Metrics users can select to fill out the bracket
bracket_metric_choices <- metric_choices |>
    lapply(function(choices) {
        choices[!choices %in% bracket_excluded_metrics]
    }) |>
    Filter(f = function(choices) length(choices) > 0)

# Create unique input IDs for each bracket metric checkbox group
bracket_metric_input_id <- function(category_name) {
    paste0(
        "bracket_metrics_",
        category_name |>
            stringr::str_to_lower() |>
            stringr::str_replace_all("[^a-z0-9]+", "_") |>
            stringr::str_remove("_$")
    )
}

# Build one first-round team slot with seed and team name
bracket_team_slot <- function(region_data, seed_value) {
    team <- region_data |>
        filter(seed == seed_value) |>
        pull(TeamName)
    
    if (length(team) == 0) {
        team <- "TBD"
    } else {
        team <- team[[1]]
    }
    
    div(
        class = "bracket-team",
        span(class = "bracket-seed", seed_value),
        span(class = "bracket-team-name", team)
    )
}

# Show the winner's seed and name in later bracket rounds
bracket_advance_label <- function(team_row) {
    if (is.null(team_row) || nrow(team_row) == 0) {
        return(NULL)
    }
    
    div(
        class = "bracket-advance-label",
        span(class = "bracket-seed", team_row$seed[[1]]),
        span(class = "bracket-team-name", team_row$TeamName[[1]])
    )
}

# Empty bracket line that can be filled after the bracket is simulated
bracket_blank_slot <- function(round_class, team_row = NULL) {
    div(
        class = paste("bracket-advance-slot", round_class),
        div(
            class = "bracket-advance-line",
            bracket_advance_label(team_row)
        )
    )
}

# Build one round of a region, either first-round teams or winner slots
bracket_round <- function(region_data, side, round_number, region_results = NULL) {
    if (round_number == 1) {
        return(
            div(
                class = "bracket-round bracket-round-1",
                lapply(seq_len(nrow(bracket_seed_order)), function(i) {
                    game <- bracket_seed_order[i, ]
                    
                    div(
                        class = "bracket-game",
                        bracket_team_slot(region_data, game$top_seed),
                        bracket_team_slot(region_data, game$bottom_seed)
                    )
                })
            )
        )
    }
    
    round_slots <- c(
        "bracket-round-2" = 8,
        "bracket-round-3" = 4,
        "bracket-round-4" = 2,
        "bracket-round-5" = 1
    )
    round_class <- paste0("bracket-round-", round_number)
    round_key <- paste0("round_", round_number)
    round_teams <- if (!is.null(region_results)) region_results[[round_key]] else NULL
    
    div(
        class = paste("bracket-round", round_class),
        lapply(seq_len(round_slots[[round_class]]), function(i) {
            team_row <- if (!is.null(round_teams) && length(round_teams) >= i) {
                round_teams[[i]]
            } else {
                NULL
            }
            
            bracket_blank_slot(round_class, team_row)
        })
    )
}

# Build a full region panel for the bracket layout
bracket_region_panel <- function(region_name, side = "left", bracket_results = NULL) {
    region_data <- bracket_2026 |>
        filter(region == region_name)
    round_order <- if (side == "left") 1:5 else 5:1
    region_results <- if (!is.null(bracket_results)) bracket_results$regions[[region_name]] else NULL
    
    div(
        class = paste(
            "bracket-region",
            paste0("bracket-side-", side),
            paste0("bracket-region-", stringr::str_to_lower(region_name))
        ),
        div(
            class = "bracket-region-grid",
            lapply(round_order, function(round_number) {
                bracket_round(region_data, side, round_number, region_results)
            })
        ),
        div(class = "bracket-region-title", region_name)
    )
}

# Compare two teams across selected metrics and return the winner
compare_bracket_teams <- function(team_one, team_two, selected_metrics) {
    if (length(selected_metrics) == 0) {
        return(if (team_one$seed[[1]] <= team_two$seed[[1]]) team_one else team_two)
    }
    
    team_one_score <- 0
    team_two_score <- 0
    
    for (metric_name in selected_metrics) {
        value_one <- team_one[[metric_name]][[1]]
        value_two <- team_two[[metric_name]][[1]]
        
        if (is.na(value_one) && is.na(value_two)) {
            next
        } else if (is.na(value_one)) {
            team_two_score <- team_two_score + 1
        } else if (is.na(value_two)) {
            team_one_score <- team_one_score + 1
        } else if (value_one != value_two) {
            team_one_wins_metric <- if (metric_name %in% lower_is_better_metrics) {
                value_one < value_two
            } else {
                value_one > value_two
            }
            
            if (team_one_wins_metric) {
                team_one_score <- team_one_score + 1
            } else {
                team_two_score <- team_two_score + 1
            }
        }
    }
    
    if (team_one_score > team_two_score) {
        team_one
    } else if (team_two_score > team_one_score) {
        team_two
    } else if (team_one$seed[[1]] <= team_two$seed[[1]]) {
        team_one
    } else {
        team_two
    }
}

# Simulate all games inside one region
simulate_bracket_region <- function(region_name, selected_metrics) {
    region_data <- bracket_2026 |>
        filter(region == region_name)
    
    current_round <- lapply(seq_len(nrow(bracket_seed_order)), function(i) {
        game <- bracket_seed_order[i, ]
        
        top_team <- region_data |>
            filter(seed == game$top_seed) |>
            slice(1)
        bottom_team <- region_data |>
            filter(seed == game$bottom_seed) |>
            slice(1)
        
        compare_bracket_teams(top_team, bottom_team, selected_metrics)
    })
    
    round_2 <- current_round
    round_3 <- lapply(seq(1, length(round_2), by = 2), function(i) {
        compare_bracket_teams(round_2[[i]], round_2[[i + 1]], selected_metrics)
    })
    round_4 <- lapply(seq(1, length(round_3), by = 2), function(i) {
        compare_bracket_teams(round_3[[i]], round_3[[i + 1]], selected_metrics)
    })
    round_5 <- list(compare_bracket_teams(round_4[[1]], round_4[[2]], selected_metrics))
    
    list(
        round_2 = round_2,
        round_3 = round_3,
        round_4 = round_4,
        round_5 = round_5,
        champion = round_5[[1]]
    )
}

# Simulate the regional winners, Final Four, title game, and champion
simulate_full_bracket <- function(selected_metrics) {
    regions <- setNames(
        lapply(c("East", "South", "West", "Midwest"), simulate_bracket_region, selected_metrics),
        c("East", "South", "West", "Midwest")
    )
    
    left_finalist <- compare_bracket_teams(
        regions$East$champion,
        regions$South$champion,
        selected_metrics
    )
    right_finalist <- compare_bracket_teams(
        regions$West$champion,
        regions$Midwest$champion,
        selected_metrics
    )
    champion <- compare_bracket_teams(left_finalist, right_finalist, selected_metrics)
    
    list(
        regions = regions,
        finalists = list(left_finalist, right_finalist),
        champion = champion
    )
}

# Reusable Home page card
home_card <- function(title, value, subtitle = NULL) {
    div(
        class = "home-card",
        div(class = "home-card-title", title),
        div(class = "home-card-value", value),
        if (!is.null(subtitle)) div(class = "home-card-subtitle", subtitle)
    )
}

# Reusable clickable team link that opens the Team Summary page
team_summary_link <- function(team_name) {
    tags$a(
        team_name,
        href = "#",
        class = "team-link home-card-team-link",
        onclick = sprintf(
            "Shiny.setInputValue('team_clicked', %s, {priority: 'event'}); return false;",
            jsonlite::toJSON(team_name, auto_unbox = TRUE)
        )
    )
}

# UI

ui <- page_fluid(
    
    theme = bs_theme(
        version = 5,
        bg = "#F5F7FB",
        fg = "#172033",
        primary = "#0B3D91",
        secondary = "#EAF2FF",
        base_font = font_google("Inter"),
        heading_font = font_google("Inter")
    ),
    
    tags$head(
        tags$style(HTML("
        :root {
            --kp-blue: #0B3D91;
            --kp-blue-dark: #082B63;
            --kp-blue-soft: #EAF2FF;
            --kp-ink: #172033;
            --kp-muted: #5D6B82;
            --kp-line: #D9E2EF;
            --kp-bg: #F5F7FB;
            --kp-card: #FFFFFF;
            --kp-accent: #F26A2E;
        }

        body {
            background-color: var(--kp-bg);
            color: var(--kp-ink);
            margin: 0;
            padding: 0;
        }

        a {
            transition: background-color 0.16s ease, color 0.16s ease, border-color 0.16s ease;
        }

        /* -------------------------------
           HEADER
        -------------------------------- */

        .kp-header {
            background-color: var(--kp-card);
            border-bottom: 3px double var(--kp-blue);
            box-shadow: 0 1px 8px rgba(23, 32, 51, 0.05);
            padding: 10px 24px 0 24px;
            position: sticky;
            top: 0;
            z-index: 20;
        }

        .kp-top-row {
            display: grid;
            grid-template-columns: 1fr;
            align-items: center;
            border-bottom: 3px double var(--kp-blue);
            min-height: 48px;
        }

        .kp-title {
            text-align: center;
            color: var(--kp-blue-dark);
            font-size: 0.82rem;
            font-weight: 800;
            letter-spacing: 0.12rem;
            text-transform: uppercase;
            line-height: 1.2;
        }

        .kp-nav-row {
            display: grid;
            grid-template-columns: auto minmax(220px, 360px) 1fr;
            align-items: center;
            gap: 28px;
            padding: 16px 0;
        }

        .kp-logo-placeholder {
            color: var(--kp-blue-dark);
            font-size: 1.5rem;
            font-weight: 900;
            letter-spacing: 0;
            white-space: nowrap;
        }

        .kp-logo-img {
            display: block;
            width: 168px;
            max-width: 100%;
            height: auto;
        }

        .kp-school-search .form-group,
        .kp-school-search .selectize-control {
            margin-bottom: 0;
        }

        .kp-school-search .selectize-input {
            min-height: 38px;
            padding: 8px 12px !important;
        }

        .kp-school-search .selectize-input,
        .kp-school-search .selectize-dropdown {
            font-size: 0.88rem;
        }

        .kp-nav {
            display: flex;
            align-items: center;
            justify-content: flex-end;
            gap: 6px;
            flex-wrap: wrap;
        }

        .kp-nav .kp-nav-link {
            color: var(--kp-muted) !important;
            text-decoration: none !important;
            font-size: 0.92rem;
            font-weight: 750;
            letter-spacing: 0;
            padding: 8px 12px;
            border-radius: 8px;
            cursor: pointer;
        }

        .kp-nav .kp-nav-link:hover,
        .kp-nav .kp-nav-link.is-active {
            background-color: var(--kp-blue-soft);
            color: var(--kp-blue-dark) !important;
        }

        .kp-nav .kp-nav-link:focus {
            box-shadow: 0 0 0 3px rgba(11, 61, 145, 0.15) !important;
        }

        /* -------------------------------
           YEAR BUTTONS
        -------------------------------- */

        .year-row {
            display: flex;
            flex-wrap: wrap;
            gap: 6px;
            align-items: center;
            justify-content: center;
        }

        .year-link {
            color: var(--kp-blue) !important;
            text-decoration: none !important;
            font-weight: 800;
            font-size: 0.85rem;
            line-height: 1;
            padding: 7px 9px;
            border-radius: 6px;
            border: 1px solid var(--kp-line);
            background-color: var(--kp-card);
        }

        .year-link:hover {
            background-color: var(--kp-blue);
            border-color: var(--kp-blue);
            color: white !important;
        }

        .year-link.selected-year {
            background-color: var(--kp-blue) !important;
            color: white !important;
            border-color: var(--kp-blue) !important;
        }

        /* -------------------------------
           PAGE CONTENT
        -------------------------------- */

        .main-content {
            max-width: 1320px;
            margin: 0 auto;
            padding: 28px 24px 44px 24px;
        }

        .page-title {
            color: var(--kp-blue-dark);
            font-size: 1.75rem;
            font-weight: 900;
            letter-spacing: 0;
            margin-bottom: 18px;
            text-align: center;
        }

        .page-subtitle {
            color: var(--kp-muted);
            font-size: 1rem;
            margin-bottom: 22px;
        }

        .card {
            border: 1px solid var(--kp-line) !important;
            border-radius: 8px !important;
            box-shadow: 0 1px 3px rgba(23, 32, 51, 0.06);
            background-color: var(--kp-card) !important;
        }

        .card-header {
            background-color: var(--kp-card) !important;
            color: var(--kp-blue-dark) !important;
            font-weight: 800;
            border-bottom: 1px solid var(--kp-line) !important;
            border-radius: 8px 8px 0 0 !important;
        }

        .home-card {
            background-color: var(--kp-card);
            border: 1px solid var(--kp-line);
            border-top: 4px solid var(--kp-blue);
            border-radius: 8px;
            box-shadow: 0 1px 3px rgba(23, 32, 51, 0.06);
            padding: 16px;
            min-height: 118px;
        }

        .home-card-title {
            color: var(--kp-muted);
            font-size: 0.76rem;
            font-weight: 850;
            text-transform: uppercase;
            letter-spacing: 0.04rem;
            margin-bottom: 8px;
        }

        .home-card-value {
            color: var(--kp-blue);
            font-size: 1.3rem;
            font-weight: 900;
            line-height: 1.15;
        }

        .home-card-subtitle {
            color: var(--kp-muted);
            font-size: 0.9rem;
            margin-top: 7px;
        }

        .home-rank-note {
            color: var(--kp-muted);
            font-size: 0.9rem;
            font-weight: 650;
            margin: -10px 0 18px 0;
        }

        .data-page-shell {
            margin: 0 auto;
            max-width: 940px;
        }

        .data-writing-card {
            padding: 18px;
        }

        .data-writing-content {
            color: var(--kp-ink);
            font-size: 1rem;
            line-height: 1.65;
            min-height: 460px;
        }

        .data-writing-content p {
            margin-bottom: 16px;
        }

        label {
            color: var(--kp-blue-dark);
            font-weight: 750;
            margin-bottom: 6px;
        }

        .form-select, .form-control, .selectize-input {
            border-color: var(--kp-line) !important;
            border-radius: 8px !important;
            color: var(--kp-ink) !important;
        }

        .control-card {
            padding: 16px;
            margin-bottom: 22px;
        }

        /* -------------------------------
           TABLES
        -------------------------------- */

        .rt-table {
            font-size: 0.9rem;
        }

        .rt-thead .rt-th {
            background-color: #F8FAFD !important;
            color: var(--kp-blue) !important;
            border-bottom: 1px solid var(--kp-line) !important;
            font-weight: 850 !important;
            text-transform: uppercase;
            letter-spacing: 0.03rem;
        }

        .rt-tbody .rt-tr:hover .rt-td {
            background-color: var(--kp-blue-soft) !important;
        }

        .team-link {
            color: var(--kp-blue) !important;
            cursor: pointer;
            font-weight: 800;
            text-decoration: none !important;
        }

        .team-link:hover {
            color: var(--kp-blue-dark) !important;
            text-decoration: underline !important;
        }

        /* -------------------------------
           TEAM SUMMARY
        -------------------------------- */

        .team-summary-shell {
            max-width: 930px;
            margin: 0 auto;
        }

        .team-summary-back {
            display: inline-block;
            color: var(--kp-blue) !important;
            font-size: 0.88rem;
            font-weight: 850;
            margin-bottom: 14px;
            padding: 7px 10px;
            text-decoration: none !important;
        }

        .team-summary-back:hover {
            color: var(--kp-blue-dark) !important;
            text-decoration: underline !important;
        }

        .team-summary-header {
            align-items: center;
            border-bottom: 3px solid var(--kp-blue);
            display: flex;
            gap: 14px;
            justify-content: center;
            margin: 0 auto 16px auto;
            padding-bottom: 14px;
            text-align: center;
        }

        .team-summary-logo {
            height: 54px;
            object-fit: contain;
            width: 54px;
        }

        .team-summary-title {
            color: #30333A;
            font-size: 2rem;
            font-weight: 900;
            letter-spacing: 0;
            line-height: 1.1;
        }

        .team-summary-year-card {
            margin-bottom: 22px;
        }

        .summary-scale {
            align-items: end;
            color: #9ABBC0;
            display: grid;
            font-size: 0.82rem;
            font-weight: 900;
            grid-template-columns: minmax(145px, 240px) 1fr 70px;
            margin-bottom: 6px;
            text-transform: uppercase;
        }

        .summary-scale-labels {
            display: grid;
            grid-template-columns: repeat(3, 1fr);
            text-align: center;
        }

        .summary-scale-labels span:first-child {
            color: #315FB1;
        }

        .summary-scale-labels span:last-child {
            color: #D12E2E;
        }

        .summary-section {
            margin-bottom: 28px;
        }

        .summary-section-title {
            border-bottom: 3px solid var(--kp-blue);
            color: #050505;
            font-size: 1.35rem;
            font-weight: 900;
            margin-bottom: 10px;
            padding: 0 0 8px 0;
        }

        .summary-stat-row {
            align-items: center;
            display: grid;
            gap: 10px;
            grid-template-columns: minmax(145px, 240px) 1fr 70px;
            margin: 6px 0;
        }

        .summary-stat-name {
            color: #5D6268;
            font-size: 0.94rem;
            font-weight: 750;
            overflow-wrap: anywhere;
            text-align: right;
        }

        .summary-bar {
            background: linear-gradient(
                90deg,
                rgba(49, 95, 177, 0.12) 0%,
                rgba(151, 190, 193, 0.18) 50%,
                rgba(209, 46, 46, 0.10) 100%
            );
            height: 24px;
            overflow: visible;
            position: relative;
        }

        .summary-bar::before,
        .summary-bar::after {
            background-color: rgba(255, 255, 255, 0.55);
            content: '';
            height: 100%;
            position: absolute;
            top: 0;
            width: 3px;
            z-index: 2;
        }

        .summary-bar::before {
            left: 50%;
        }

        .summary-bar::after {
            left: 95%;
        }

        .summary-bar-fill {
            height: 100%;
            min-width: 3px;
        }

        .summary-bar-fill.low {
            background-color: #315FB1;
        }

        .summary-bar-fill.mid {
            background-color: #9ABBC0;
        }

        .summary-bar-fill.high {
            background-color: #D94B43;
        }

        .summary-percentile {
            align-items: center;
            background-color: #9ABBC0;
            border: 3px solid white;
            border-radius: 999px;
            color: white;
            display: flex;
            font-size: 0.82rem;
            font-weight: 900;
            height: 32px;
            justify-content: center;
            position: absolute;
            top: 50%;
            transform: translate(-50%, -50%);
            width: 32px;
            z-index: 3;
        }

        .summary-percentile.low {
            background-color: #315FB1;
        }

        .summary-percentile.high {
            background-color: #D94B43;
        }

        .summary-stat-value {
            color: #5D6268;
            font-size: 0.92rem;
            font-weight: 800;
            text-align: right;
        }

        .summary-empty {
            color: var(--kp-muted);
            padding: 20px;
            text-align: center;
        }

        /* -------------------------------
           COMPARE TEAMS
        -------------------------------- */

        .compare-shell {
            max-width: 1060px;
            margin: 0 auto;
        }

        .compare-controls {
            display: grid;
            gap: 16px;
            grid-template-columns: repeat(2, minmax(0, 1fr));
            margin-bottom: 22px;
        }

        .compare-team-panel {
            padding: 16px;
        }

        .compare-team-heading {
            color: var(--kp-blue-dark);
            font-size: 1rem;
            font-weight: 900;
            margin-bottom: 12px;
        }

        .compare-year-label {
            color: var(--kp-blue-dark);
            font-size: 0.9rem;
            font-weight: 750;
            margin-bottom: 6px;
        }

        .compare-team-panel .year-row {
            justify-content: flex-start;
            margin-bottom: 12px;
        }

        .compare-win-card {
            padding: 18px;
            margin-bottom: 26px;
        }

        .compare-win-title {
            color: var(--kp-blue-dark);
            font-size: 1.05rem;
            font-weight: 900;
            margin-bottom: 12px;
            text-align: center;
        }

        .compare-win-row {
            align-items: center;
            display: grid;
            gap: 14px;
            grid-template-columns: minmax(130px, 1fr) 2fr minmax(130px, 1fr);
        }

        .compare-win-team {
            color: var(--kp-ink);
            font-size: 0.95rem;
            font-weight: 850;
            overflow-wrap: anywhere;
            text-align: center;
        }

        .compare-win-bar {
            background-color: var(--kp-line);
            border-radius: 999px;
            display: grid;
            grid-template-columns: var(--team-one-prob, 50%) 1fr;
            height: 26px;
            overflow: hidden;
        }

        .compare-win-bar-one {
            background-color: var(--kp-blue);
        }

        .compare-win-bar-two {
            background-color: var(--kp-accent);
        }

        .compare-win-prob {
            color: var(--kp-blue-dark);
            font-size: 1.5rem;
            font-weight: 950;
            line-height: 1;
        }

        .compare-win-prob.two {
            color: #B94720;
        }

        .compare-note {
            color: var(--kp-muted);
            font-size: 0.82rem;
            margin-top: 10px;
            text-align: center;
        }

        .compare-section {
            margin-bottom: 26px;
        }

        .compare-section-title {
            border-bottom: 3px solid var(--kp-blue);
            color: #050505;
            font-size: 1.2rem;
            font-weight: 900;
            margin-bottom: 8px;
            padding-bottom: 8px;
        }

        .compare-row,
        .compare-header-row {
            align-items: center;
            display: grid;
            gap: 12px;
            grid-template-columns: minmax(140px, 1fr) minmax(95px, 120px) minmax(68px, 86px) minmax(95px, 120px);
            padding: 7px 0;
        }

        .compare-header-row {
            color: var(--kp-muted);
            font-size: 0.76rem;
            font-weight: 900;
            text-transform: uppercase;
        }

        .compare-row {
            border-bottom: 1px solid var(--kp-line);
        }

        .compare-metric-name {
            color: #4F5968;
            font-weight: 750;
        }

        .compare-value {
            color: var(--kp-ink);
            font-weight: 850;
            text-align: right;
        }

        .compare-value.is-edge {
            color: var(--kp-blue);
        }

        .compare-edge {
            align-items: center;
            color: var(--kp-muted);
            display: flex;
            font-size: 0.78rem;
            font-weight: 900;
            justify-content: center;
            min-height: 30px;
            text-align: center;
            text-transform: uppercase;
        }

        .compare-edge-logo {
            display: block;
            height: 28px;
            max-width: 38px;
            object-fit: contain;
        }

        .compare-empty {
            color: var(--kp-muted);
            padding: 20px;
            text-align: center;
        }

        /* -------------------------------
           BRACKET FILLER
        -------------------------------- */

        .bracket-workbench {
            align-items: start;
            display: grid;
            gap: 18px;
            grid-template-columns: 285px minmax(0, 1fr);
        }

        .bracket-metric-panel {
            max-height: calc(100vh - 180px);
            overflow-y: auto;
            padding: 16px;
            position: sticky;
            top: 156px;
        }

        .bracket-panel-title {
            color: var(--kp-blue-dark);
            font-size: 1.05rem;
            font-weight: 900;
            margin-bottom: 8px;
        }

        .bracket-panel-copy {
            color: var(--kp-muted);
            font-size: 0.86rem;
            line-height: 1.35;
            margin-bottom: 14px;
        }

        .bracket-metric-section {
            border-top: 1px solid var(--kp-line);
            padding-top: 12px;
            margin-top: 12px;
        }

        .bracket-metric-section-title {
            color: var(--kp-blue-dark);
            font-size: 0.88rem;
            font-weight: 900;
            margin-bottom: 7px;
        }

        .bracket-metric-section .form-check {
            margin-bottom: 4px;
        }

        .bracket-metric-section label {
            color: var(--kp-ink);
            font-size: 0.78rem;
            font-weight: 650;
            line-height: 1.2;
        }

        .bracket-fill-button {
            background-color: var(--kp-blue) !important;
            border-color: var(--kp-blue) !important;
            border-radius: 8px !important;
            color: white !important;
            font-weight: 900 !important;
            margin-top: 16px;
            width: 100%;
        }

        .bracket-download-button {
            background-color: var(--kp-card) !important;
            border: 1px solid var(--kp-blue) !important;
            border-radius: 8px !important;
            color: var(--kp-blue) !important;
            font-weight: 900 !important;
            margin-top: 8px;
            width: 100%;
        }

        .bracket-shell {
            background-color: #FFFFFF;
            border: 10px solid #0B4ACB;
            box-shadow: 0 2px 8px rgba(23, 32, 51, 0.08);
            margin: 0 auto;
            max-width: 1560px;
            min-width: 1240px;
            overflow-x: auto;
            padding: 16px 22px 20px 22px;
        }

        .bracket-round-labels {
            color: #111111;
            display: grid;
            font-size: 0.72rem;
            font-weight: 850;
            gap: 14px;
            grid-template-columns: 1fr 320px 1fr;
            line-height: 1.12;
            margin-bottom: 12px;
            text-align: center;
        }

        .bracket-round-label-row {
            display: grid;
            grid-template-columns: repeat(5, minmax(72px, 1fr));
        }

        .bracket-center-labels {
            display: grid;
            grid-template-columns: 1fr 1fr 1fr;
        }

        .bracket-canvas {
            display: grid;
            gap: 14px;
            grid-template-columns: minmax(430px, 1fr) 320px minmax(430px, 1fr);
            grid-template-rows: 1fr 1fr;
            min-height: 800px;
        }

        .bracket-center {
            align-items: center;
            display: flex;
            flex-direction: column;
            gap: 20px;
            grid-column: 2;
            grid-row: 1 / span 2;
            justify-content: center;
            margin: 0 auto;
            min-width: 320px;
            text-align: center;
        }

        .bracket-main-title {
            color: #111111;
            font-size: 1.35rem;
            font-weight: 950;
            line-height: 1.12;
        }

        .bracket-championship {
            align-items: center;
            border: 1px solid #555555;
            border-radius: 8px;
            display: flex;
            height: 74px;
            justify-content: center;
            position: relative;
            width: 148px;
        }

        .bracket-championship-line {
            align-items: center;
            border-bottom: 1px solid #555555;
            display: flex;
            justify-content: center;
            min-height: 22px;
            width: 100px;
        }

        .bracket-champion-line-name {
            background-color: #FFFFFF;
            color: #111111;
            font-size: 0.66rem;
            font-weight: 850;
            line-height: 1.05;
            overflow-wrap: anywhere;
            padding: 0 4px;
            text-align: center;
        }

        .bracket-title-game {
            align-items: center;
            display: grid;
            grid-template-columns: 86px 148px 86px;
            justify-content: center;
            width: 320px;
        }

        .bracket-finalist {
            align-items: center;
            border-bottom: 1px solid #555555;
            display: flex;
            min-height: 34px;
        }

        .bracket-finalist.left {
            justify-content: flex-end;
        }

        .bracket-finalist.right {
            justify-content: flex-start;
        }

        .bracket-finalist .bracket-advance-label {
            max-width: 86px;
        }

        .bracket-center-text {
            color: #111111;
            font-size: 0.92rem;
            font-weight: 900;
            line-height: 1.15;
        }

        .bracket-champion-result {
            align-items: center;
            display: grid;
            gap: 6px;
            justify-items: center;
            min-height: 90px;
        }

        .bracket-champion-title {
            color: #111111;
            font-size: 0.9rem;
            font-weight: 950;
            line-height: 1;
        }

        .bracket-champion-logo {
            display: block;
            height: 44px;
            max-width: 58px;
            object-fit: contain;
        }

        .bracket-champion-name {
            color: #111111;
            font-size: 0.78rem;
            font-weight: 900;
            line-height: 1.05;
            overflow-wrap: anywhere;
            text-align: center;
        }

        .bracket-region-east,
        .bracket-region-south {
            grid-column: 1;
        }

        .bracket-region-west,
        .bracket-region-midwest {
            grid-column: 3;
        }

        .bracket-region-east,
        .bracket-region-west {
            grid-row: 1;
        }

        .bracket-region-south,
        .bracket-region-midwest {
            grid-row: 2;
        }

        .bracket-region {
            display: grid;
            grid-template-rows: 1fr auto;
            min-width: 0;
            position: relative;
        }

        .bracket-region-title {
            display: none;
        }

        .bracket-region-grid {
            display: grid;
            gap: 0;
            grid-template-columns: repeat(5, minmax(78px, 1fr));
            height: 100%;
            min-height: 360px;
        }

        .bracket-round {
            display: grid;
            min-width: 0;
        }

        .bracket-round-1 {
            grid-template-rows: repeat(8, 1fr);
        }

        .bracket-round-2 {
            grid-template-rows: repeat(8, 1fr);
        }

        .bracket-round-3 {
            grid-template-rows: repeat(4, 1fr);
        }

        .bracket-round-4 {
            grid-template-rows: repeat(2, 1fr);
        }

        .bracket-round-5 {
            grid-template-rows: 1fr;
        }

        .bracket-game {
            display: grid;
            grid-template-rows: 1fr 1fr;
            min-height: 44px;
            position: relative;
        }

        .bracket-game::before,
        .bracket-advance-slot::before {
            border-bottom: 1px solid #555555;
            content: '';
            position: absolute;
            top: 50%;
            width: 100%;
        }

        .bracket-side-left .bracket-game::before,
        .bracket-side-left .bracket-advance-slot::before {
            left: 0;
        }

        .bracket-side-right .bracket-game::before,
        .bracket-side-right .bracket-advance-slot::before {
            right: 0;
        }

        .bracket-team {
            align-items: center;
            display: grid;
            gap: 3px;
            grid-template-columns: 18px minmax(0, 1fr);
            min-height: 22px;
            padding: 0 4px;
            position: relative;
            z-index: 1;
        }

        .bracket-side-right .bracket-team {
            grid-template-columns: 20px minmax(0, 1fr);
        }

        .bracket-team + .bracket-team {
            border-top: 0;
        }

        .bracket-team::after {
            border-bottom: 1px solid #555555;
            content: '';
            position: absolute;
            top: 50%;
            width: 100%;
            z-index: 0;
        }

        .bracket-side-left .bracket-team::after {
            left: 0;
        }

        .bracket-side-right .bracket-team::after {
            right: 0;
        }

        .bracket-seed {
            align-items: center;
            background-color: #FFFFFF;
            color: #111111;
            display: flex;
            font-size: 0.58rem;
            font-weight: 650;
            height: 16px;
            justify-content: flex-end;
            line-height: 1;
            position: relative;
            width: 16px;
            z-index: 1;
        }

        .bracket-team-name {
            background-color: #FFFFFF;
            color: #111111;
            font-size: 0.58rem;
            font-weight: 650;
            line-height: 1.08;
            min-width: 0;
            overflow-wrap: anywhere;
            padding-right: 3px;
            position: relative;
            white-space: normal;
            z-index: 1;
        }

        .bracket-side-right .bracket-team-name {
            padding-left: 3px;
            padding-right: 0;
        }

        .bracket-advance-slot {
            align-items: center;
            display: flex;
            position: relative;
        }

        .bracket-advance-line {
            align-items: center;
            display: flex;
            height: 100%;
            position: relative;
            width: 100%;
        }

        .bracket-advance-label {
            align-items: center;
            display: grid;
            gap: 3px;
            grid-template-columns: 18px minmax(0, 1fr);
            min-height: 22px;
            padding: 0 4px;
            width: 100%;
            z-index: 1;
        }

        .bracket-side-left .bracket-game::after,
        .bracket-side-left .bracket-advance-slot::after {
            border-right: 1px solid #555555;
            content: '';
            height: 50%;
            position: absolute;
            right: 0;
            top: 25%;
        }

        .bracket-side-right .bracket-game::after,
        .bracket-side-right .bracket-advance-slot::after {
            border-left: 1px solid #555555;
            content: '';
            height: 50%;
            left: 0;
            position: absolute;
            top: 25%;
        }

        .bracket-round-5 .bracket-advance-slot::after {
            height: 0;
        }

        .bracket-round-5 .bracket-advance-slot::before {
            width: 100%;
        }

        /* -------------------------------
           SIDEBAR
        -------------------------------- */
        
        .page-title-sidebar {
            color: var(--kp-blue-dark);
            font-size: 1.2rem;
            font-weight: 900;
            margin-bottom: 8px;
        }
        
        .page-subtitle-sidebar {
            color: var(--kp-muted);
            font-size: 0.9rem;
            line-height: 1.35;
            margin-bottom: 18px;
        }
        
        .sidebar {
            background-color: var(--kp-card) !important;
            border-right: 1px solid var(--kp-line);
        }
        
        /* -------------------------------
           SIDEBAR INPUT BOXES
        -------------------------------- */
        
        .sidebar .form-select,
        .sidebar .form-control,
        .sidebar .selectize-input {
            background-color: var(--kp-card) !important;
            color: var(--kp-ink) !important;
            border-color: var(--kp-line) !important;
            border-radius: 8px !important;
        }
        
        .sidebar .selectize-dropdown,
        .sidebar .selectize-dropdown-content,
        .sidebar .selectize-dropdown .option {
            background-color: white !important;
            color: #073B73 !important;
        }
        
        .sidebar .form-check-input {
            background-color: var(--kp-card) !important;
            border-color: var(--kp-blue-dark) !important;
        }

        @media (max-width: 900px) {
            .kp-header {
                padding: 0 16px;
                position: static;
            }

            .kp-top-row {
                grid-template-columns: 1fr;
                gap: 8px;
                padding: 12px 0;
            }

            .kp-nav-row {
                grid-template-columns: 1fr;
                gap: 12px;
                padding: 14px 0;
            }

            .kp-logo-placeholder {
                text-align: center;
            }

            .kp-logo-img {
                margin: 0 auto;
            }

            .kp-school-search {
                margin: 0 auto;
                max-width: 420px;
                width: 100%;
            }

            .kp-nav {
                justify-content: center;
            }

            .main-content {
                padding: 22px 14px 36px 14px;
            }

            .page-title {
                font-size: 1.45rem;
            }

            .team-summary-header {
                align-items: center;
                flex-direction: column;
            }

            .team-summary-title {
                font-size: 1.55rem;
            }

            .summary-scale,
            .summary-stat-row {
                grid-template-columns: 110px 1fr 52px;
            }

            .summary-stat-name,
            .summary-stat-value {
                font-size: 0.78rem;
            }

            .compare-controls,
            .compare-win-row {
                grid-template-columns: 1fr;
            }

            .compare-row,
            .compare-header-row {
                grid-template-columns: minmax(110px, 1fr) 72px 56px 72px;
                gap: 8px;
            }

            .bracket-shell {
                min-width: 980px;
            }
        }
    "))
    ),

    tags$script(src = "https://cdnjs.cloudflare.com/ajax/libs/html2canvas/1.4.1/html2canvas.min.js"),

    tags$script(HTML("
        $(document).on('click', '.kp-nav-link', function() {
            $('.kp-nav-link').removeClass('is-active');
            $(this).addClass('is-active');
        });

        $(document).on('click', '#download_bracket_png', function() {
            var bracket = document.querySelector('.bracket-shell');

            if (!bracket) {
                alert('There is no bracket to download yet.');
                return;
            }

            if (typeof html2canvas === 'undefined') {
                alert('PNG export is still loading. Please try again in a moment.');
                return;
            }

            html2canvas(bracket, {
                backgroundColor: '#FFFFFF',
                scale: 2,
                useCORS: true,
                logging: false,
                windowWidth: bracket.scrollWidth,
                windowHeight: bracket.scrollHeight
            }).then(function(canvas) {
                var link = document.createElement('a');
                link.download = '2026-march-madness-bracket.png';
                link.href = canvas.toDataURL('image/png');
                link.click();
            });
        });

        $(function() {
            $('#go_home').addClass('is-active');
        });
    ")),
    
    # CUSTOM HEADER

    div(
        class = "kp-header",
        
        div(
            class = "kp-top-row",
            
            div(
                class = "kp-title",
                "Advanced Analysis of College Basketball"
            )
        ),
        
        div(
            class = "kp-nav-row",
            
            div(
                class = "kp-logo-placeholder",
                tags$img(
                    src = "https://kenpom.com/assets/kenpom_new.png",
                    alt = "kenpom.com",
                    class = "kp-logo-img"
                )
            ),

            div(
                class = "kp-school-search",
                selectizeInput(
                    inputId = "global_team_search",
                    label = NULL,
                    choices = c("", sort(unique(kenpom_plot$TeamName))),
                    selected = "",
                    options = list(
                        placeholder = "Search school",
                        allowEmptyOption = TRUE
                    )
                )
            ),
            
            div(
                class = "kp-nav",
                actionLink("go_home", "Home", class = "kp-nav-link"),
                actionLink("go_data", "Data", class = "kp-nav-link"),
                actionLink("go_efficiency", "Visualization Explorer", class = "kp-nav-link"),
                actionLink("go_compare", "Compare Teams", class = "kp-nav-link"),
                actionLink("go_bracket", "Bracket Filler", class = "kp-nav-link")
            )
        )
    ),
    

    # MAIN CONTENT WITH HIDDEN NAVIGATION

    
    div(
        class = "main-content",
        
        navset_hidden(
            id = "main_nav",
            selected = "Home",
            
            # HOME PAGE
            
            nav_panel(
                "Home",
                
                uiOutput("home_page_title"),
                
                card(
                    class = "control-card",
                    uiOutput("home_year_buttons")
                ),

                div(
                    class = "home-rank-note",
                    "The number next to a team name indicates its tournament seed; the number next to a metric indicates its rank among Division I teams."
                ),
                
                layout_columns(
                    col_widths = c(3, 3, 3, 3),
                    uiOutput("home_best_overall"),
                    uiOutput("home_best_offense"),
                    uiOutput("home_best_defense"),
                    uiOutput("home_fastest_team")
                ),
                
                card(
                    reactableOutput("home_table")
                )
            ),

            # DATA PAGE

            nav_panel(
                "Data",

                div(
                    class = "data-page-shell",
                    div(class = "page-title", "Data"),
                    card(
                        class = "data-writing-card",
                        div(
                            class = "data-writing-content",
                            h3("Story + Communication"),
                            h4("Research Question"),
                            p("Which team-strength metrics best explain how Division I men's college basketball teams compare across seasons, and how can those metrics be used to evaluate team matchups and make informed bracket predictions?"),
                            h4("Takeaways"),
                            p("Users should:"),
                            tags$ul(
                                tags$li("Learn how teams compare across offensive efficiency, defensive efficiency, tempo, shooting, rebounding, turnovers, roster size, and experience."),
                                tags$li("Identify which teams are strongest overall and which teams stand out in specific statistical categories."),
                                tags$li("See how data can be used to fill out a bracket based on the metrics they value most."),
                            ),
                            h4("Data Source"),
                            p(
                                "This data comes from Ken Pomeroy's college basketball database, ",
                                tags$a(
                                    href = "https://kenpom.com",
                                    "kenpom.com",
                                    target = "_blank"
                                ),
                                ". More specifically, the stats come from the Summary, Four Factors, Point Distribution, Height/Experience, and Misc. Team Stats tabs that are available via a paid subscription. I combined all of the separate files from these tabs."
                            ),
                            p("Each row in the data represents a single team's performance in a single season."),
                            p("Key Variables:"),
                            p("AdjO – Adjusted offensive efficiency – An estimate of the offensive efficiency (points scored per 100 possessions) a team would have against the average D-I defense."),
                            p("AdjD – Adjusted defensive efficiency – An estimate of the defensive efficiency (points allowed per 100 possessions) a team would have against the average D-I offense."),
                            p("AdjT – Adjusted tempo – An estimate of the tempo (possessions per 40 minutes) a team would have against the team that wants to play at an average D-I tempo."),
                            p(
                                "More information on all variables can be found on Ken Pomeroy's ",
                                tags$a(
                                    href = "https://kenpom.com/blog/ratings-glossary/",
                                    "Ratings Glossary",
                                    target = "_blank"
                                ),
                                ", ",
                                tags$a(
                                    href = "https://kenpom.com/blog/stats-explained/",
                                    "Stats Explained",
                                    target = "_blank"
                                ),
                                ", and ",
                                tags$a(
                                    href = "https://kenpom.com/blog/four-factors/",
                                    "Four Factors",
                                    target = "_blank"
                                ),
                                " pages."
                            ),
                            p("The scope of inference for this data is Division I men’s college basketball teams from 2002-2026.")
                        )
                    )
                )
            ),

            # TEAM SUMMARY PAGE

            nav_panel(
                "Team Summary",

                div(
                    class = "team-summary-shell",
                    actionLink(
                        "team_summary_back_home",
                        "Back to Home",
                        class = "team-summary-back"
                    ),
                    uiOutput("team_summary_header"),

                    card(
                        class = "control-card team-summary-year-card",
                        uiOutput("team_summary_year_buttons")
                    ),

                    uiOutput("team_summary_percentiles")
                )
            ),
            
            # VISUALIZATION EXPLORER
            
            nav_panel(
                "Visualization Explorer",
                
                layout_sidebar(
                    sidebar = sidebar(
                        width = 285,
                        
                        div(class = "page-title-sidebar", "Visualization Explorer"),
                        
                        div(
                            class = "page-subtitle-sidebar",
                            "Choose any two metrics to explore how teams compare across a selected season."
                        ),
                        
                        selectInput(
                            inputId = "viz_season",
                            label = "Season",
                            choices = seasons,
                            selected = max(seasons, na.rm = TRUE)
                        ),
                        
                        selectInput(
                            inputId = "viz_x_category",
                            label = "Choose X-Axis Category",
                            choices = get_available_viz_category_choices(max(seasons, na.rm = TRUE)),
                            selected = "Offense"
                        ),
                        
                        selectInput(
                            inputId = "viz_x",
                            label = "Choose X-Axis Metric",
                            choices = metric_choices[["Offense"]],
                            selected = "AdjOE"
                        ),
                        
                        selectInput(
                            inputId = "viz_y_category",
                            label = "Choose Y-Axis Category",
                            choices = get_available_viz_category_choices(max(seasons, na.rm = TRUE)),
                            selected = "Defense"
                        ),

                        selectInput(
                            inputId = "viz_y",
                            label = "Choose Y-Axis Metric",
                            choices = metric_choices[["Defense"]],
                            selected = "AdjDE"
                        ),
                        
                        checkboxInput(
                            inputId = "viz_logos",
                            label = "Use team logos",
                            value = FALSE
                        )
                    ),
                    
                    card(
                        plotlyOutput("viz_plot", height = "750px")
                    )
                )
            ),
            
            # BRACKET FILLER PAGE

            nav_panel(
                "Bracket Filler",
                
                div(
                    class = "bracket-workbench",
                    card(
                        class = "bracket-metric-panel",
                        div(class = "bracket-panel-title", "Build Your Bracket"),
                        div(
                            class = "bracket-panel-copy",
                            "Select the metrics that matter most to you. Each matchup will advance the team with the stronger score across your selected variables. (Tiebreaker: Seed)"
                        ),
                        actionButton(
                            inputId = "fill_bracket",
                            label = "Fill out my bracket!",
                            class = "bracket-fill-button"
                        ),
                        actionButton(
                            inputId = "download_bracket_png",
                            label = "Download bracket PNG",
                            class = "bracket-download-button"
                        ),
                        lapply(names(bracket_metric_choices), function(category_name) {
                            div(
                                class = "bracket-metric-section",
                                div(class = "bracket-metric-section-title", category_name),
                                checkboxGroupInput(
                                    inputId = bracket_metric_input_id(category_name),
                                    label = NULL,
                                    choices = bracket_metric_choices[[category_name]],
                                    selected = character(0)
                                )
                            )
                        })
                    ),
                    uiOutput("bracket_display")
                )
            ),
            
            # COMPARE TEAMS PAGE
            
            nav_panel(
                "Compare Teams",

                div(
                    class = "compare-shell",
                    div(class = "page-title", "Compare Teams"),

                    div(
                        class = "compare-controls",
                        card(
                            class = "compare-team-panel",
                            div(class = "compare-team-heading", "Team 1"),
                            div(class = "compare-year-label", "Year"),
                            uiOutput("compare_year_one_buttons"),
                            selectizeInput(
                                inputId = "compare_team_one",
                                label = "Team",
                                choices = sort(unique(kenpom_plot$TeamName)),
                                selected = NULL,
                                options = list(placeholder = "Select team")
                            )
                        ),
                        card(
                            class = "compare-team-panel",
                            div(class = "compare-team-heading", "Team 2"),
                            div(class = "compare-year-label", "Year"),
                            uiOutput("compare_year_two_buttons"),
                            selectizeInput(
                                inputId = "compare_team_two",
                                label = "Team",
                                choices = sort(unique(kenpom_plot$TeamName)),
                                selected = NULL,
                                options = list(placeholder = "Select team")
                            )
                        )
                    ),

                    uiOutput("compare_win_probability"),
                    uiOutput("compare_metric_sections")
                )
            )
            
        )
    )
)

# SERVER

server <- function(input, output, session) {
    
    # CUSTOM TOP NAVIGATION

    observeEvent(input$go_home, {
        nav_select("main_nav", selected = "Home")
    })

    observeEvent(input$go_data, {
        nav_select("main_nav", selected = "Data")
    })
    
    observeEvent(input$go_efficiency, {
        nav_select("main_nav", selected = "Visualization Explorer")
    })
    
    observeEvent(input$go_compare, {
        nav_select("main_nav", selected = "Compare Teams")
    })
    
    observeEvent(input$go_bracket, {
        nav_select("main_nav", selected = "Bracket Filler")
    })

    observeEvent(input$team_summary_back_home, {
        nav_select("main_nav", selected = "Home")
    })
    
    # Store the user's current selections across pages
    home_selected_season <- reactiveVal(max(seasons, na.rm = TRUE))
    selected_team <- reactiveVal(NULL)
    filled_bracket <- reactiveVal(NULL)
    compare_selected_year_one <- reactiveVal(max(seasons, na.rm = TRUE))
    compare_selected_year_two <- reactiveVal(max(seasons, na.rm = TRUE))

    # Build clickable year buttons for the Compare Teams page
    make_compare_year_buttons <- function(selected_year, input_prefix) {
        div(
            class = "year-row",
            lapply(sort(seasons), function(yr) {
                actionLink(
                    inputId = paste0(input_prefix, "_", yr),
                    label = sprintf("%02d", yr %% 100),
                    class = ifelse(
                        yr == selected_year,
                        "year-link selected-year",
                        "year-link"
                    )
                )
            })
        )
    }

    output$compare_year_one_buttons <- renderUI({
        make_compare_year_buttons(compare_selected_year_one(), "compare_year_one")
    })

    output$compare_year_two_buttons <- renderUI({
        make_compare_year_buttons(compare_selected_year_two(), "compare_year_two")
    })

    # Update Compare Teams year selections when a year button is clicked
    for (yr in seasons) {
        local({
            selected_year <- yr

            observeEvent(input[[paste0("compare_year_one_", selected_year)]], {
                compare_selected_year_one(selected_year)
            }, ignoreInit = TRUE)

            observeEvent(input[[paste0("compare_year_two_", selected_year)]], {
                compare_selected_year_two(selected_year)
            }, ignoreInit = TRUE)
        })
    }

    # Gather all bracket metrics selected in the checkbox groups
    selected_bracket_metrics <- reactive({
        unlist(
            lapply(names(bracket_metric_choices), function(category_name) {
                metrics <- input[[bracket_metric_input_id(category_name)]]
                if (is.null(metrics)) character(0) else metrics
            }),
            use.names = FALSE
        )
    })

    # Fill the bracket after the user chooses at least one metric
    observeEvent(input$fill_bracket, {
        metrics <- selected_bracket_metrics()
        
        if (length(metrics) == 0) {
            showNotification(
                "Select at least one metric before filling out the bracket.",
                type = "warning"
            )
            return()
        }
        
        filled_bracket(simulate_full_bracket(metrics))
    })

    # Draw either the blank bracket or the completed bracket
    output$bracket_display <- renderUI({
        bracket_results <- filled_bracket()
        champion <- if (!is.null(bracket_results)) bracket_results$champion else NULL
        finalists <- if (!is.null(bracket_results)) bracket_results$finalists else list(NULL, NULL)
        
        div(
            class = "bracket-shell",
            div(
                class = "bracket-round-labels",
                div(
                    class = "bracket-round-label-row",
                    div("First Round"),
                    div("Second Round"),
                    div("Sweet 16"),
                    div("Elite 8"),
                    div("Final Four")
                ),
                div(
                    class = "bracket-center-labels",
                    div(),
                    div("Championship"),
                    div()
                ),
                div(
                    class = "bracket-round-label-row",
                    div("Final Four"),
                    div("Elite 8"),
                    div("Sweet 16"),
                    div("Second Round"),
                    div("First Round")
                )
            ),
            div(
                class = "bracket-canvas",
                bracket_region_panel("East", "left", bracket_results),
                bracket_region_panel("West", "right", bracket_results),
                div(
                    class = "bracket-center",
                    div(class = "bracket-main-title", "2026 Men's NCAA Bracket"),
                    div(class = "bracket-center-text", "National", br(), "Championship"),
                    div(
                        class = "bracket-title-game",
                        div(
                            class = "bracket-finalist left",
                            bracket_advance_label(finalists[[1]])
                        ),
                        div(
                            class = "bracket-championship",
                            div(
                                class = "bracket-championship-line",
                                if (!is.null(champion)) {
                                    span(class = "bracket-champion-line-name", champion$TeamName[[1]])
                                }
                            )
                        ),
                        div(
                            class = "bracket-finalist right",
                            bracket_advance_label(finalists[[2]])
                        )
                    ),
                    div(class = "bracket-center-text", "Indianapolis, IN"),
                    if (!is.null(champion)) {
                        div(
                            class = "bracket-champion-result",
                            div(class = "bracket-champion-title", "Champion:"),
                            tags$img(
                                src = champion$logo[[1]],
                                alt = paste(champion$TeamName[[1]], "logo"),
                                class = "bracket-champion-logo"
                            ),
                            div(class = "bracket-champion-name", champion$TeamName[[1]])
                        )
                    }
                ),
                bracket_region_panel("South", "left", bracket_results),
                bracket_region_panel("Midwest", "right", bracket_results)
            )
        )
    })
    
    output$home_page_title <- renderUI({
        selected_year <- home_selected_season()
        
        if (selected_year < 100) {
            selected_year <- 2000 + selected_year
        }
        
        div(
            class = "page-title",
            paste(selected_year, "Pomeroy College Basketball Ratings")
        )
    })
    
    output$home_year_buttons <- renderUI({
        div(
            class = "year-row",
            lapply(sort(seasons), function(yr) {
                actionLink(
                    inputId = paste0("home_year_", yr),
                    label = sprintf("%02d", yr %% 100),
                    class = ifelse(
                        yr == home_selected_season(),
                        "year-link selected-year",
                        "year-link"
                    )
                )
            })
        )
    })
    
    lapply(seasons, function(yr) {
        observeEvent(input[[paste0("home_year_", yr)]], {
            home_selected_season(yr)
        })
    })

    output$team_summary_year_buttons <- renderUI({
        div(
            class = "year-row",
            lapply(sort(seasons), function(yr) {
                actionLink(
                    inputId = paste0("team_summary_year_", yr),
                    label = sprintf("%02d", yr %% 100),
                    class = ifelse(
                        yr == home_selected_season(),
                        "year-link selected-year",
                        "year-link"
                    )
                )
            })
        )
    })

    lapply(seasons, function(yr) {
        observeEvent(input[[paste0("team_summary_year_", yr)]], {
            home_selected_season(yr)
        })
    })

    # Open Team Summary when a team name is clicked
    observeEvent(input$team_clicked, {
        req(input$team_clicked)
        selected_team(input$team_clicked)
        nav_select("main_nav", selected = "Team Summary")
    })

    # Header search opens the most recent available Team Summary for a school
    observeEvent(input$global_team_search, {
        req(input$global_team_search)

        searched_team <- input$global_team_search
        searched_team_seasons <- kenpom_plot |>
            filter(TeamName == searched_team) |>
            pull(Season)

        if (length(searched_team_seasons) > 0) {
            home_selected_season(max(searched_team_seasons, na.rm = TRUE))
        }

        selected_team(searched_team)
        nav_select("main_nav", selected = "Team Summary")
        updateSelectizeInput(session, "global_team_search", selected = "")
    }, ignoreInit = TRUE)
    
    # HOME DATA

    # Filter the main dataset to the selected Home/Team Summary season
    home_data <- reactive({
        kenpom_plot |>
            filter(Season == home_selected_season())
    }) |>
        bindCache(home_selected_season())

    # Team dropdown choices for a selected Compare Teams year
    compare_team_choices <- function(selected_year) {
        kenpom_plot |>
            filter(Season == selected_year) |>
            pull(TeamName) |>
            unique() |>
            sort()
    }

    # Keep Team 1 choices in sync with the selected Team 1 year
    observeEvent(compare_selected_year_one(), {
        choices <- compare_team_choices(compare_selected_year_one())
        selected <- if (!is.null(input$compare_team_one) && input$compare_team_one %in% choices) {
            input$compare_team_one
        } else {
            choices[1]
        }

        updateSelectizeInput(
            session,
            inputId = "compare_team_one",
            choices = choices,
            selected = selected,
            server = TRUE
        )
    }, ignoreInit = FALSE)

    # Keep Team 2 choices in sync with the selected Team 2 year
    observeEvent(compare_selected_year_two(), {
        choices <- compare_team_choices(compare_selected_year_two())
        default_team <- if (length(choices) >= 2) choices[2] else choices[1]
        selected <- if (!is.null(input$compare_team_two) && input$compare_team_two %in% choices) {
            input$compare_team_two
        } else {
            default_team
        }

        updateSelectizeInput(
            session,
            inputId = "compare_team_two",
            choices = choices,
            selected = selected,
            server = TRUE
        )
    }, ignoreInit = FALSE)

    # Pull the two selected team-season rows for comparison
    compare_rows <- reactive({
        req(input$compare_team_one, input$compare_team_two)

        team_one <- kenpom_plot |>
            filter(
                Season == compare_selected_year_one(),
                TeamName == input$compare_team_one
            ) |>
            slice(1)

        team_two <- kenpom_plot |>
            filter(
                Season == compare_selected_year_two(),
                TeamName == input$compare_team_two
            ) |>
            slice(1)

        req(nrow(team_one) == 1, nrow(team_two) == 1)

        list(team_one = team_one, team_two = team_two)
    })

    # Show a simple win probability estimate based on AdjEM difference
    output$compare_win_probability <- renderUI({
        teams <- compare_rows()
        team_one <- teams$team_one
        team_two <- teams$team_two

        adj_em_one <- team_one$AdjEM[[1]]
        adj_em_two <- team_two$AdjEM[[1]]

        if (is.na(adj_em_one) || is.na(adj_em_two)) {
            return(
                card(
                    class = "compare-win-card",
                    div(class = "compare-empty", "AdjEM is unavailable for this matchup.")
                )
            )
        }

        adj_em_diff <- adj_em_one - adj_em_two
        team_one_prob <- plogis(adj_em_diff / 11)
        team_two_prob <- 1 - team_one_prob

        card(
            class = "compare-win-card",
            div(class = "compare-win-title", "AdjEM-Based Win Probability"),
            div(
                class = "compare-win-row",
                div(
                    class = "compare-win-team",
                    div(team_one$TeamName[[1]]),
                    div(class = "compare-win-prob", percent(team_one_prob, accuracy = 1))
                ),
                div(
                    class = "compare-win-bar",
                    style = paste0("--team-one-prob: ", team_one_prob * 100, "%;"),
                    div(class = "compare-win-bar-one"),
                    div(class = "compare-win-bar-two")
                ),
                div(
                    class = "compare-win-team",
                    div(team_two$TeamName[[1]]),
                    div(class = "compare-win-prob two", percent(team_two_prob, accuracy = 1))
                )
            ),
            div(
                class = "compare-note",
                paste0(
                    "Neutral estimate from AdjEM difference: ",
                    number(adj_em_diff, accuracy = 0.1),
                    " points."
                )
            )
        )
    })

    # Build the metric-by-metric comparison table
    output$compare_metric_sections <- renderUI({
        teams <- compare_rows()
        team_one <- teams$team_one
        team_two <- teams$team_two

        section_choices <- team_summary_metric_choices

        make_compare_row <- function(metric_name, metric_label) {
            value_one <- team_one[[metric_name]][[1]]
            value_two <- team_two[[metric_name]][[1]]

            edge_team <- NULL
            edge_fallback <- "Even"
            team_one_edge <- FALSE
            team_two_edge <- FALSE

            if (!is.na(value_one) && !is.na(value_two) && value_one != value_two) {
                team_one_edge <- if (metric_name %in% lower_is_better_metrics) {
                    value_one < value_two
                } else {
                    value_one > value_two
                }
                team_two_edge <- !team_one_edge
                edge_team <- if (team_one_edge) team_one$TeamName[[1]] else team_two$TeamName[[1]]
                edge_fallback <- if (team_one_edge) "Team 1" else "Team 2"
            } else if (is.na(value_one) || is.na(value_two)) {
                edge_fallback <- "--"
            }

            edge_logo <- if (!is.null(edge_team) && team_one$TeamName[[1]] != team_two$TeamName[[1]]) {
                logo_file_server <- file.path("www", "images", make_logo_filename(edge_team))
                logo_src <- file.path("images", make_logo_filename(edge_team))

                if (file.exists(logo_file_server)) {
                    tags$img(
                        src = logo_src,
                        alt = paste(edge_team, "logo"),
                        class = "compare-edge-logo"
                    )
                } else {
                    edge_fallback
                }
            } else {
                edge_fallback
            }

            div(
                class = "compare-row",
                div(class = "compare-metric-name", metric_label),
                div(
                    class = paste("compare-value", if (team_one_edge) "is-edge" else ""),
                    ifelse(is.na(value_one), "--", number(value_one, accuracy = 0.1))
                ),
                div(class = "compare-edge", edge_logo),
                div(
                    class = paste("compare-value", if (team_two_edge) "is-edge" else ""),
                    ifelse(is.na(value_two), "--", number(value_two, accuracy = 0.1))
                )
            )
        }

        tagList(
            lapply(names(section_choices), function(section_name) {
                metrics <- section_choices[[section_name]]

                div(
                    class = "compare-section",
                    div(class = "compare-section-title", section_name),
                    div(
                        class = "compare-header-row",
                        div("Metric"),
                        div(team_one$TeamName[[1]], style = "text-align: right;"),
                        div("Edge", style = "text-align: center;"),
                        div(team_two$TeamName[[1]], style = "text-align: right;")
                    ),
                    tagList(purrr::imap(metrics, make_compare_row))
                )
            })
        )
    })
    
    # Top Home cards for best overall, offense, defense, and tempo
    output$home_best_overall <- renderUI({
        d <- home_data()
        top <- d |> arrange(desc(AdjEM)) |> slice(1)
        
        home_card(
            title = "Best Overall",
            value = team_summary_link(top$TeamName[[1]]),
            subtitle = paste0("AdjEM: ", round(top$AdjEM, 1))
        )
    })
    
    output$home_best_offense <- renderUI({
        d <- home_data()
        top <- d |> arrange(desc(AdjOE)) |> slice(1)
        
        home_card(
            title = "Best Offense",
            value = team_summary_link(top$TeamName[[1]]),
            subtitle = paste0("AdjOE: ", round(top$AdjOE, 1))
        )
    })
    
    output$home_best_defense <- renderUI({
        d <- home_data()
        top <- d |> arrange(AdjDE) |> slice(1)
        
        home_card(
            title = "Best Defense",
            value = team_summary_link(top$TeamName[[1]]),
            subtitle = paste0("AdjDE: ", round(top$AdjDE, 1))
        )
    })
    
    output$home_fastest_team <- renderUI({
        d <- home_data()
        top <- d |> arrange(desc(AdjTempo)) |> slice(1)
        
        home_card(
            title = "Fastest Team",
            value = team_summary_link(top$TeamName[[1]]),
            subtitle = paste0("Tempo: ", round(top$AdjTempo, 1))
        )
    })
    
    
    # Main Home table with clickable teams and metric ranks
    output$home_table <- renderReactable({
        
        d <- home_data() |>
            mutate(
                OverallRank = rank(-AdjEM, ties.method = "min"),
                AdjEM_rank  = rank(-AdjEM, ties.method = "min"),
                AdjOE_rank  = rank(-AdjOE, ties.method = "min"),
                AdjDE_rank  = rank(AdjDE, ties.method = "min"),
                Tempo_rank  = rank(-AdjTempo, ties.method = "min")
            ) |>
            arrange(desc(AdjEM)) |>
            select(
                Rank = OverallRank,
                Team = TeamName,
                Seed = seed,
                AdjEM,
                AdjEM_rank,
                AdjOE,
                AdjOE_rank,
                AdjDE,
                AdjDE_rank,
                Tempo = AdjTempo,
                Tempo_rank
            )
        
        reactable(
            d,
            striped = TRUE,
            highlight = TRUE,
            searchable = TRUE,
            compact = TRUE,
            pagination = FALSE,
            defaultColDef = colDef(
                style = list(color = "#000000"),
                headerStyle = list(color = "#0B3D91")
            ),
            columns = list(
                
                Rank = colDef(
                    width = 60
                ),
                
                Team = colDef(
                    minWidth = 170,
                    cell = function(value, index) {
                        
                        seed_value <- d$Seed[index]
                        
                        tagList(
                            tags$a(
                                value,
                                href = "#",
                                class = "team-link",
                                onclick = sprintf(
                                    "Shiny.setInputValue('team_clicked', %s, {priority: 'event'}); return false;",
                                    jsonlite::toJSON(value, auto_unbox = TRUE)
                                )
                            ),
                            if (!is.na(seed_value)) {
                                span(
                                    paste0(seed_value),
                                    style = "
                                    font-size: 0.7rem;
                                    font-weight: 800;
                                    margin-left: 6px;
                                    color: #111111;
                                    vertical-align: super;
                                "
                                )
                            }
                        )
                    }
                ),
                
                Seed = colDef(
                    show = FALSE
                ),
                
                AdjEM = colDef(
                    name = "AdjEM",
                    cell = function(value, index) {
                        tagList(
                            span(
                                round(value, 1),
                                style = "font-weight: 700;"
                            ),
                            span(
                                d$AdjEM_rank[index],
                                style = "
                                font-size: 0.7rem;
                                font-weight: 800;
                                margin-left: 6px;
                                color: #111111;
                                vertical-align: super;
                            "
                            )
                        )
                    }
                ),
                
                AdjOE = colDef(
                    name = "AdjOE",
                    cell = function(value, index) {
                        tagList(
                            span(
                                round(value, 1),
                                style = "font-weight: 700;"
                            ),
                            span(
                                d$AdjOE_rank[index],
                                style = "
                                font-size: 0.7rem;
                                font-weight: 800;
                                margin-left: 6px;
                                color: #111111;
                                vertical-align: super;
                            "
                            )
                        )
                    }
                ),
                
                AdjDE = colDef(
                    name = "AdjDE",
                    cell = function(value, index) {
                        tagList(
                            span(
                                round(value, 1),
                                style = "font-weight: 700;"
                            ),
                            span(
                                d$AdjDE_rank[index],
                                style = "
                                font-size: 0.7rem;
                                font-weight: 800;
                                margin-left: 6px;
                                color: #111111;
                                vertical-align: super;
                            "
                            )
                        )
                    }
                ),
                
                Tempo = colDef(
                    name = "Tempo",
                    cell = function(value, index) {
                        tagList(
                            span(
                                round(value, 1),
                                style = "font-weight: 700;"
                            ),
                            span(
                                d$Tempo_rank[index],
                                style = "
                                font-size: 0.7rem;
                                font-weight: 800;
                                margin-left: 6px;
                                color: #111111;
                                vertical-align: super;
                            "
                            )
                        )
                    }
                ),
                
                AdjEM_rank = colDef(show = FALSE),
                AdjOE_rank = colDef(show = FALSE),
                AdjDE_rank = colDef(show = FALSE),
                Tempo_rank = colDef(show = FALSE)
            )
        )
    })

    # TEAM SUMMARY DATA

    # Pull the selected team's row for the selected season
    team_summary_row <- reactive({
        req(selected_team())

        kenpom_plot |>
            filter(
                Season == home_selected_season(),
                TeamName == selected_team()
            ) |>
            slice(1)
    }) |>
        bindCache(home_selected_season(), selected_team())

    # Display the selected team's name and logo
    output$team_summary_header <- renderUI({
        team_name <- selected_team()

        if (is.null(team_name)) {
            return(div(class = "page-title", "Team Summary"))
        }

        logo_file_server <- file.path("www", "images", make_logo_filename(team_name))
        logo_src <- file.path("images", make_logo_filename(team_name))

        div(
            class = "team-summary-header",
            if (file.exists(logo_file_server)) {
                tags$img(
                    src = logo_src,
                    alt = paste(team_name, "logo"),
                    class = "team-summary-logo"
                )
            },
            div(class = "team-summary-title", team_name)
        )
    })

    # Show each selected team's metrics as percentile bars
    output$team_summary_percentiles <- renderUI({
        team_name <- selected_team()
        req(team_name)

        season_data <- home_data()
        team_row <- team_summary_row()

        if (nrow(team_row) == 0) {
            return(
                card(
                    div(
                        class = "summary-empty",
                        paste(team_name, "does not have data for", home_selected_season())
                    )
                )
            )
        }

        make_stat_row <- function(metric_name, metric_label) {
            team_value <- team_row[[metric_name]][[1]]

            metric_data <- season_data |>
                select(TeamName, value = all_of(metric_name)) |>
                filter(!is.na(value))

            percentile <- NA_real_

            if (!is.na(team_value) && nrow(metric_data) > 0) {
                rank_values <- if (metric_name %in% lower_is_better_metrics) {
                    -metric_data$value
                } else {
                    metric_data$value
                }

                metric_data <- metric_data |>
                    mutate(percentile = rank(rank_values, ties.method = "average") / n() * 100)

                percentile <- metric_data$percentile[match(team_name, metric_data$TeamName)]
            }

            percentile_label <- ifelse(is.na(percentile), "--", round(percentile))
            percentile_width <- ifelse(is.na(percentile), 0, pmax(1, pmin(100, percentile)))
            percentile_left <- ifelse(is.na(percentile), 0, pmax(4, pmin(96, percentile)))
            value_label <- ifelse(is.na(team_value), "--", scales::number(team_value, accuracy = 0.1))
            tone_class <- case_when(
                is.na(percentile) ~ "mid",
                percentile >= 70 ~ "high",
                percentile <= 30 ~ "low",
                TRUE ~ "mid"
            )

            div(
                class = "summary-stat-row",
                div(class = "summary-stat-name", metric_label),
                div(
                    class = "summary-bar",
                    div(
                        class = paste("summary-bar-fill", tone_class),
                        style = paste0("width: ", percentile_width, "%;")
                    ),
                    if (!is.na(percentile)) {
                        div(
                            class = paste("summary-percentile", tone_class),
                            style = paste0("left: ", percentile_left, "%;"),
                            percentile_label
                        )
                    }
                ),
                div(class = "summary-stat-value", value_label)
            )
        }

        section_choices <- get_available_team_summary_choices(home_selected_season())

        tagList(
            div(
                class = "summary-scale",
                div(),
                div(
                    class = "summary-scale-labels",
                    span("Low"),
                    span("Average"),
                    span("High")
                ),
                div()
            ),
            lapply(names(section_choices), function(section_name) {
                metrics <- section_choices[[section_name]]

                div(
                    class = "summary-section",
                    div(class = "summary-section-title", section_name),
                    tagList(purrr::imap(metrics, make_stat_row))
                )
            })
        )
    })
    
    # VISUALIZATION EXPLORER

    # Build the warning text when a metric is unavailable for a season
    make_viz_unavailable_message <- function(metrics, selected_season) {
        metric_labels <- purrr::map_chr(metrics, function(metric) {
            label <- get_metric_label(metric)

            if (length(label) == 0 || is.na(label)) {
                metric
            } else {
                unname(label)
            }
        }) |>
            unique()

        if (length(metric_labels) == 1) {
            paste0(metric_labels, " is not available for ", selected_season, ".")
        } else {
            paste0(paste(metric_labels, collapse = " and "), " are not available for ", selected_season, ".")
        }
    }

    # Update available categories when the Visualization Explorer season changes
    observeEvent(input$viz_season, {
        
        req(input$viz_season)
        selected_season <- as.integer(input$viz_season)
        available_categories <- get_available_viz_category_choices(selected_season)
        available_choices <- get_available_metric_choices(selected_season)
        available_values <- unlist(available_choices, use.names = FALSE)
        available_category_values <- unname(available_categories)
        
        current_x_category <- input$viz_x_category
        current_y_category <- input$viz_y_category
        current_metrics <- c(isolate(input$viz_x), isolate(input$viz_y))
        unavailable_metrics <- current_metrics[
            !is.na(current_metrics) &
                current_metrics != "" &
                !current_metrics %in% available_values
        ]

        if (length(unavailable_metrics) > 0) {
            unavailable_message <- make_viz_unavailable_message(unavailable_metrics, selected_season)
            showNotification(unavailable_message, type = "warning")
        }
        
        new_x_category <- if (!is.null(current_x_category) && current_x_category %in% available_category_values) {
            current_x_category
        } else {
            "Offense"
        }
        
        new_y_category <- if (!is.null(current_y_category) && current_y_category %in% available_category_values) {
            current_y_category
        } else {
            "Defense"
        }
        
        updateSelectInput(
            session,
            inputId = "viz_x_category",
            choices = available_categories,
            selected = new_x_category
        )
        
        updateSelectInput(
            session,
            inputId = "viz_y_category",
            choices = available_categories,
            selected = new_y_category
        )
        
    }, ignoreInit = FALSE)

    # Update X-axis metric choices when the season or X category changes
    observeEvent(list(input$viz_season, input$viz_x_category), {
        
        req(input$viz_season)
        available_choices <- get_available_metric_choices(as.integer(input$viz_season))
        x_category <- input$viz_x_category
        
        if (is.null(x_category) || !x_category %in% names(available_choices)) {
            x_category <- "Offense"
        }
        
        x_choices <- available_choices[[x_category]]
        
        new_x <- if (!is.null(input$viz_x) && input$viz_x %in% unname(x_choices)) {
            input$viz_x
        } else if ("AdjOE" %in% unname(x_choices)) {
            "AdjOE"
        } else {
            unname(x_choices)[1]
        }
        
        updateSelectInput(
            session,
            inputId = "viz_x",
            choices = x_choices,
            selected = new_x
        )
        
    }, ignoreInit = FALSE)

    # Update Y-axis metric choices when the season or Y category changes
    observeEvent(list(input$viz_season, input$viz_y_category), {
        
        req(input$viz_season)
        available_choices <- get_available_metric_choices(as.integer(input$viz_season))
        y_category <- input$viz_y_category
        
        if (is.null(y_category) || !y_category %in% names(available_choices)) {
            y_category <- "Defense"
        }
        
        y_choices <- available_choices[[y_category]]
        
        new_y <- if (!is.null(input$viz_y) && input$viz_y %in% unname(y_choices)) {
            input$viz_y
        } else if ("AdjDE" %in% unname(y_choices)) {
            "AdjDE"
        } else {
            unname(y_choices)[1]
        }
        
        updateSelectInput(
            session,
            inputId = "viz_y",
            choices = y_choices,
            selected = new_y
        )
        
    }, ignoreInit = FALSE)
    
    # Data used by the Plotly scatterplot
    viz_data <- reactive({
        
        available_choices <- get_available_metric_choices(as.integer(input$viz_season))
        available_values <- unlist(available_choices, use.names = FALSE)
        
        req(input$viz_x, input$viz_y)
        req(input$viz_x %in% available_values)
        req(input$viz_y %in% available_values)
        
        kenpom_plot |>
            filter(
                Season == input$viz_season,
                !is.na(.data[[input$viz_x]]),
                !is.na(.data[[input$viz_y]])
            )
    }) |>
        bindCache(input$viz_season, input$viz_x, input$viz_y)
    
    # Draw the Visualization Explorer plot
    output$viz_plot <- renderPlotly({
        
        d <- viz_data()
        req(nrow(d) > 0)
        
        x_metric <- input$viz_x
        y_metric <- input$viz_y
        
        x_label <- get_metric_label(x_metric)
        y_label <- get_metric_label(y_metric)
        
        d <- d |>
            mutate(
                x_value = .data[[x_metric]],
                y_value = .data[[y_metric]],
                hover_text = paste0(
                    "<b>", TeamName, "</b><br>",
                    x_label, ": ", round(x_value, 2), "<br>",
                    y_label, ": ", round(y_value, 2)
                )
            )
        
        x_avg <- mean(d$x_value, na.rm = TRUE)
        y_avg <- mean(d$y_value, na.rm = TRUE)
        
        x_range <- range(d$x_value, na.rm = TRUE)
        y_range <- range(d$y_value, na.rm = TRUE)
        
        logo_sizex <- diff(x_range) * 0.035
        logo_sizey <- diff(y_range) * 0.035
        
        if (isTRUE(input$viz_logos)) {
            
            p <- plot_ly(
                data = d,
                x = ~x_value,
                y = ~y_value,
                type = "scatter",
                mode = "markers",
                text = ~hover_text,
                hoverinfo = "text",
                marker = list(
                    color = "rgba(0, 0, 0, 0)",
                    size = 18,
                    line = list(
                        color = "rgba(0, 0, 0, 0)",
                        width = 0
                    )
                )
            )
            
            logo_data <- d |>
                mutate(
                    logo_file_server = file.path("www", "images", make_logo_filename(TeamName)),
                    logo_file_plotly = file.path("images", make_logo_filename(TeamName))
                ) |>
                filter(file.exists(logo_file_server))
            
            logo_images <- lapply(seq_len(nrow(logo_data)), function(i) {
                list(
                    source = logo_data$logo_file_plotly[i],
                    x = logo_data$x_value[i],
                    y = logo_data$y_value[i],
                    xref = "x",
                    yref = "y",
                    sizex = logo_sizex,
                    sizey = logo_sizey,
                    xanchor = "center",
                    yanchor = "middle",
                    sizing = "contain",
                    opacity = 1,
                    layer = "above"
                )
            })
            
        } else {
            
            p <- plot_ly(
                data = d,
                x = ~x_value,
                y = ~y_value,
                type = "scatter",
                mode = "markers",
                text = ~hover_text,
                hoverinfo = "text",
                marker = list(
                    color = "#001E9A",
                    size = 8,
                    opacity = 0.75,
                    line = list(
                        color = "white",
                        width = 1
                    )
                )
            )
            
            logo_images <- list()
        }
        
        y_axis_settings <- list(
            title = y_label,
            gridcolor = "#D8E8FF",
            zerolinecolor = "#D8E8FF"
        )
        
        if (y_metric %in% lower_is_better_metrics) {
            y_axis_settings$autorange <- "reversed"
        }
        
        p |>
            layout(
                title = list(
                    text = paste0(
                        x_label, " vs. ", y_label,
                        " — ", input$viz_season
                    ),
                    font = list(
                        color = "#073B73",
                        size = 20
                    )
                ),
                
                xaxis = list(
                    title = x_label,
                    gridcolor = "#D8E8FF",
                    zerolinecolor = "#D8E8FF"
                ),
                
                yaxis = y_axis_settings,
                
                shapes = list(
                    list(
                        type = "line",
                        x0 = x_avg,
                        x1 = x_avg,
                        y0 = min(d$y_value, na.rm = TRUE),
                        y1 = max(d$y_value, na.rm = TRUE),
                        line = list(
                            color = "#B7D6FF",
                            width = 2,
                            dash = "dash"
                        )
                    ),
                    list(
                        type = "line",
                        x0 = min(d$x_value, na.rm = TRUE),
                        x1 = max(d$x_value, na.rm = TRUE),
                        y0 = y_avg,
                        y1 = y_avg,
                        line = list(
                            color = "#B7D6FF",
                            width = 2,
                            dash = "dash"
                        )
                    )
                ),
                
                images = logo_images,
                
                paper_bgcolor = "#F7FBFF",
                plot_bgcolor = "white",
                
                hoverlabel = list(
                    bgcolor = "white",
                    bordercolor = "#001E9A",
                    font = list(color = "#073B73")
                ),
                
                margin = list(
                    l = 70,
                    r = 30,
                    t = 80,
                    b = 70
                )
            )
    }) |>
        bindCache(input$viz_season, input$viz_x, input$viz_y, input$viz_logos)
}

# RUN APP

shinyApp(ui = ui, server = server)

# I received assistance from ChatGPT on this project. 
# I used it mostly for help with structuring the Shiny app, specifically with the use of HTML.