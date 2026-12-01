##### FBS-FCS VoA Rating Adjustment #####
### For the 2026 season: In this script, I will read in the VoA ratings from FBS and FCS (calculated separately)
## and I will apply them to previous games and evaluate the impact of D1 subdivision on what the margin actually is compared to what would be expected without an adjustment
### actually
## might just read in the games, build a mixed effects model with home field advantage, team 1 subdivision, team 2 subdivision, and take the coefficient from each subdivision
## win margin would be the target variable
### also added resume VoA to this script so it's using the full FBS and FCS ratings to calculate the Resume Score
##### loading packages #####
library(pacman)
p_load(here, tidyverse, lme4, arrow, cfbfastR, gt, gtExtras, dtplyr, data.table)

### Inputting year
year <- readline(prompt = "What Year is it? ")
### Inputting most recent cfb week number
cfb_week <- readline(prompt = "What week just occurred? ")

### Text Strings and file pathways
output_dir <- here("Outputs", "RVoA", paste0("VoA", year))
week_text <- "Week"
resume_text <- "FBS Resume"
VoA_Top25_text <- "Vortex of Accuracy Top 25"
VoA_text <- "FBS Vortex of Accuracy"
top25_png <- "FBSVoATop25.png"
fulltable_png <- "FBSVoAFullTable.png"
resumetop25_file_pathway <- paste(
  year,
  # week_text,
  # cfb_week,
  resume_text,
  "_",
  top25_png,
  sep = ""
)
resumefulltable_file_pathway <- paste(
  year,
  # week_text,
  # cfb_week,
  resume_text,
  "_",
  fulltable_png,
  sep = ""
)
##### VoA Subdivision-based ratings adjustment #####
if (as.integer(cfb_week) == 0) {
  ##### Preseason ratings adjustment #####
  ### reading in most recent VoAs
  FBS_VoA <- read_parquet(here(
    "Data",
    paste0("VoA", year),
    paste0(
      year,
      week_text,
      0,
      "_FBSVoA.parquet"
    )
  )) |>
    select(school, classification, conference, VoA_Rating_Ovr)
  ### reading in FCS VoA now
  FCS_VoA <- read_parquet(here(
    "Data",
    paste0("VoA", year),
    paste0(
      year,
      week_text,
      0,
      "_FCSVoA.parquet"
    )
  )) |>
    select(school, classification, conference, VoA_Rating_Ovr)

  ### binding FBS and FCS VoAs together rowwise
  AllD1VoA <- rbind(FBS_VoA, FCS_VoA)

  ### loading games
  Games <- cfbd_game_info(as.integer(year) - 1)
  GamesHomeAway <- Games |>
    select(game_id, home_team, away_team)
  Games_Adj <- Games |>
    filter(home_team %in% AllD1VoA$school & away_team %in% AllD1VoA$school) |>
    pivot_longer(
      cols = c("home_team", "away_team"),
      names_to = "home_away_col_names",
      values_to = "team"
    ) |>
    left_join(GamesHomeAway, by = "game_id") |>
    mutate(
      team = as.factor(team),
      opp_team = as.factor(case_when(
        home_away_col_names == "home_team" ~ away_team,
        TRUE ~ home_team
      )),
      team_subdivision = case_when(
        team == home_team ~ home_division,
        TRUE ~ away_division
      ),
      opp_team_subdivision = case_when(
        opp_team == home_team ~ home_division,
        TRUE ~ away_division
      ),
      team_points = case_when(
        team == home_team ~ home_points,
        TRUE ~ away_points
      ),
      opp_team_points = case_when(
        opp_team == home_team ~ home_points,
        TRUE ~ away_points
      ),
      hfa = as.factor(case_when(
        neutral_site == TRUE ~ 0,
        home_team == team ~ 1,
        TRUE ~ -1
      ))
    ) |>
    mutate(team_margin = team_points - opp_team_points)

  ### fitting mixed effects model, treating team and opposing team subdivisions as random effects
  set.seed(802)
  Subdivision_mixed_model <- lmer(
    team_margin ~ hfa + (1 | team_subdivision) + (1 | opp_team_subdivision),
    data = Games_Adj
  )

  write_rds(
    Subdivision_mixed_model,
    here("Data", "FittedModels", "FBSFCSOvrlVoAEffects.rds"),
    compress = "gz"
  )

  subdivision_effects <- ranef(Subdivision_mixed_model)

  subdivision_diff <- max(subdivision_effects$team_subdivision$`(Intercept)`) -
    min(subdivision_effects$team_subdivision$`(Intercept)`)

  ### Final All D1 DF
  FinalAllD1VoA <- AllD1VoA |>
    mutate(
      VoA_Rating_Ovr = case_when(
        classification == "fcs" ~ VoA_Rating_Ovr - (subdivision_diff / 2),
        TRUE ~ VoA_Rating_Ovr + (subdivision_diff / 2)
      ),
    ) |>
    mutate(VoA_Ranking_Ovr = dense_rank(desc(VoA_Rating_Ovr))) |>
    arrange(desc(VoA_Rating_Ovr))

  write_csv(
    FinalAllD1VoA,
    here(
      "Data",
      paste0("VoA", year),
      paste0("AllD1", year, week_text, cfb_week, "VoA.csv")
    )
  )
  ### writing out current VoA csv to different folder so I can easily read it in for rendering a table on my website
  write_csv(
    FinalAllD1VoA,
    here(
      "Data",
      paste0("CurrentAllD1VoA.csv")
    )
  )
} else {
  ##### Post Week 1 VoA subdivision-based ratings adjustment #####
  ### not refitting the mixed effects model to evaluate general margin difference between FBS and FCS because there's not enough data to justify it until the end of the season I think
  ## even if there was it seems like a hassle
  ### actually might just combine two seasons worth of data, previous year and whatever's occurred in the current season, see below team/VoA loads

  ### reading in previous VoAs
  FBS_VoA <- read_parquet(here(
    "Data",
    paste0("VoA", year),
    paste0(
      year,
      week_text,
      cfb_week,
      "_FBSVoA.parquet"
    )
  )) |>
    select(school, classification, conference, VoA_Rating_Ovr)
  ### reading in FCS VoA now
  FCS_VoA <- read_parquet(here(
    "Data",
    paste0("VoA", year),
    paste0(
      year,
      week_text,
      cfb_week,
      "_FCSVoA.parquet"
    )
  )) |>
    select(school, classification, conference, VoA_Rating_Ovr)

  ### binding FBS and FCS VoAs together rowwise
  AllD1VoA <- rbind(FBS_VoA, FCS_VoA)

  ### loading games
  Games_PY1 <- cfbd_game_info(as.integer(year) - 1)
  GamesHomeAway_PY1 <- Games_PY1 |>
    select(game_id, home_team, away_team)
  Games_Adj_PY1 <- Games_PY1 |>
    filter(home_team %in% AllD1VoA$school & away_team %in% AllD1VoA$school) |>
    pivot_longer(
      cols = c("home_team", "away_team"),
      names_to = "home_away_col_names",
      values_to = "team"
    ) |>
    left_join(GamesHomeAway_PY1, by = "game_id") |>
    mutate(
      team = as.factor(team),
      opp_team = as.factor(case_when(
        home_away_col_names == "home_team" ~ away_team,
        TRUE ~ home_team
      )),
      team_subdivision = case_when(
        team == home_team ~ home_division,
        TRUE ~ away_division
      ),
      opp_team_subdivision = case_when(
        opp_team == home_team ~ home_division,
        TRUE ~ away_division
      ),
      team_points = case_when(
        team == home_team ~ home_points,
        TRUE ~ away_points
      ),
      opp_team_points = case_when(
        opp_team == home_team ~ home_points,
        TRUE ~ away_points
      ),
      hfa = as.factor(case_when(
        neutral_site == TRUE ~ 0,
        home_team == team ~ 1,
        TRUE ~ -1
      ))
    ) |>
    mutate(team_margin = team_points - opp_team_points)
  ### loading games
  Games <- cfbd_game_info(as.integer(year))
  GamesHomeAway <- Games |>
    select(game_id, home_team, away_team)
  Games_Adj <- Games |>
    filter(home_team %in% AllD1VoA$school & away_team %in% AllD1VoA$school) |>
    pivot_longer(
      cols = c("home_team", "away_team"),
      names_to = "home_away_col_names",
      values_to = "team"
    ) |>
    left_join(GamesHomeAway, by = "game_id") |>
    mutate(
      team = as.factor(team),
      opp_team = as.factor(case_when(
        home_away_col_names == "home_team" ~ away_team,
        TRUE ~ home_team
      )),
      team_subdivision = case_when(
        team == home_team ~ home_division,
        TRUE ~ away_division
      ),
      opp_team_subdivision = case_when(
        opp_team == home_team ~ home_division,
        TRUE ~ away_division
      ),
      team_points = case_when(
        team == home_team ~ home_points,
        TRUE ~ away_points
      ),
      opp_team_points = case_when(
        opp_team == home_team ~ home_points,
        TRUE ~ away_points
      ),
      hfa = as.factor(case_when(
        neutral_site == TRUE ~ 0,
        home_team == team ~ 1,
        TRUE ~ -1
      ))
    ) |>
    mutate(team_margin = team_points - opp_team_points)

  ### binding previous season's games and current season's games
  Games_Adj <- rbind(Games_Adj_PY1, Games_Adj)

  ### copied and pasted from mixed effects model fit in preseason
  # subdivision_diff <- 29.300704011082225

  ##### fitting mixed effects model, treating team and opposing team subdivisions as random effects #####
  set.seed(802)
  Subdivision_mixed_model <- lmer(
    team_margin ~ hfa + (1 | team_subdivision) + (1 | opp_team_subdivision),
    data = Games_Adj
  )

  write_rds(
    Subdivision_mixed_model,
    here("Data", "FittedModels", "FBSFCSOvrlVoAEffects.rds"),
    compress = "gz"
  )

  subdivision_effects <- ranef(Subdivision_mixed_model)

  subdivision_diff <- max(subdivision_effects$team_subdivision$`(Intercept)`) -
    min(subdivision_effects$team_subdivision$`(Intercept)`)

  ##### Final All D1 DF #####
  FinalAllD1VoA <- AllD1VoA |>
    mutate(
      VoA_Rating_Ovr = case_when(
        classification == "fcs" ~ VoA_Rating_Ovr - (subdivision_diff / 2),
        TRUE ~ VoA_Rating_Ovr + (subdivision_diff / 2)
      ),
    ) |>
    mutate(VoA_Ranking_Ovr = dense_rank(desc(VoA_Rating_Ovr))) |>
    arrange(desc(VoA_Rating_Ovr))

  write_csv(
    FinalAllD1VoA,
    here(
      "Data",
      paste0("VoA", year),
      paste0("AllD1", year, week_text, cfb_week, "VoA.csv")
    )
  )

  ### writing out current VoA csv to different folder so I can easily read it in for rendering a table on my website
  write_csv(
    FinalAllD1VoA,
    here(
      "Data",
      paste0("CurrentAllD1VoA.csv")
    )
  )
}

##### Resume VoA #####
### moving resume VoA here so I can do it with the combined ratings so it's not weird when including games between FBS and FCS teams
### determining mean VoA Rating of top 8 teams in VoA, comparing how this hypothetical average top 8 team would do given each team's schedule
## choosing top 8 because of future playoff expansion which seems likely if not already certain
## it really should only be 8 max but whatever, I'm gonna be just fine
### Resume VoA only created after week 9 (Week 10 - end of season)
if (as.integer(cfb_week) > 11) {
  ### adding column to FinalAllD1VoA to hold Resume VoA metric
  ## placing dummy value for now, will be filled in for loop further down
  FinalAllD1VoA <- FinalAllD1VoA |>
    mutate(Resume_VoA = -999)

  FinalAllD1VoARatings <- FinalAllD1VoA |>
    select(school, VoA_Rating_Ovr)

  ### filtering bottom 10% of VoA ratings to use as basis for random value to be used as VoA rating for teams not in VoA who play games against teams who are in the VoA
  Bottom10pctVoA <- FinalAllD1VoARatings |>
    filter(VoA_Rating_Ovr < quantile(VoA_Rating_Ovr, 0.1))

  set.seed(802)
  NonVoATeamRating <- rnorm(
    1,
    mean = mean(Bottom10pctVoA$VoA_Rating_Ovr),
    sd = sd(Bottom10pctVoA$VoA_Rating_Ovr)
  )

  ### calculating top 8 average since 8 teams is the perfect number of teams that *SHOULD* make the playoff
  ## I said what I said, fight me, "Old Men In A Room"!
  Top8 <- fread(here(
    "Data",
    paste0("VoA", year),
    paste0("AllD1", year, week_text, as.integer(cfb_week), "VoA.csv")
  )) |>
    filter(VoA_Ranking_Ovr <= 8) #|>
  # select(
  #   season,
  #   school,
  #   OffVoA_MeanRating,
  #   DefVoA_MeanRating,
  #   STVoA_MeanRating
  # )
  # Top8_off_mean <- mean(Top8$OffVoA_MeanRating)
  # Top8_def_mean <- mean(Top8$DefVoA_MeanRating)
  # Top8_st_mean <- mean(Top8$STVoA_MeanRating)
  # Top8_mean <- Top8_off_mean - Top8_def_mean + Top8_st_mean
  Top8_mean <- mean(Top8$VoA_Rating_Ovr)

  team_FinalAllD1VoARatings <- FinalAllD1VoARatings |>
    rename(team = "school", "team_VoA_rating" = "VoA_Rating_Ovr")
  opp_FinalAllD1VoARatings <- FinalAllD1VoARatings |>
    rename("opp_team" = "school", "opp_VoA_rating" = "VoA_Rating_Ovr")

  ### pulling in completed games
  completed_games <- cfbd_game_info(as.integer(year)) |>
    filter(
      home_team %in% FinalAllD1VoA$school | away_team %in% FinalAllD1VoA$school
    ) |>
    select(
      game_id,
      season,
      week,
      neutral_site,
      completed,
      home_team,
      home_points,
      away_team,
      away_points
    ) |>
    filter(completed == TRUE) |>
    mutate(temp_home = home_team, temp_away = away_team) |>
    pivot_longer(
      cols = c(home_team, away_team),
      names_to = "location",
      names_pattern = "^(home|away)_team$",
      values_to = "team"
    ) |>
    mutate(
      opp_team = if_else(location == "home", temp_away, temp_home)
    ) |>
    select(-temp_home, -temp_away) |>
    left_join(team_FinalAllD1VoARatings, by = "team") |>
    left_join(opp_FinalAllD1VoARatings, by = "opp_team") |>
    mutate(
      team_VoA_rating = case_when(
        is.na(team_VoA_rating) ~ NonVoATeamRating,
        TRUE ~ team_VoA_rating
      ),
      opp_VoA_rating = case_when(
        is.na(opp_VoA_rating) ~ NonVoATeamRating,
        TRUE ~ opp_VoA_rating
      ),
      result = case_when(
        location == "home" ~ home_points - away_points,
        TRUE ~ away_points - home_points
      ),
      projected_diff = case_when(
        neutral_site == FALSE & location == "home" ~ (team_VoA_rating + 2) -
          opp_VoA_rating,
        neutral_site == FALSE & location == "away" ~ team_VoA_rating -
          (opp_VoA_rating + 2),
        TRUE ~ team_VoA_rating - opp_VoA_rating
      ),
      top8_projected_diff = case_when(
        neutral_site == FALSE ~ (Top8_mean + 2) - opp_VoA_rating,
        TRUE ~ Top8_mean - opp_VoA_rating
      )
    ) |>
    mutate(
      resume_score = case_when(
        result < 0 ~ result - top8_projected_diff - 7,
        TRUE ~ result - top8_projected_diff
      )
    )

  ### Calculating Final Resume VoA Rating for each team
  ResumeVoA_df <- completed_games |>
    group_by(team) |>
    rename("school" = "team") |>
    summarize(ResumeVoA_rating = sum(resume_score))

  ### joining Resume Ratings to their respective subdivisional VoA dataframes
  FBS_VoA <- read_parquet(here(
    "Data",
    paste0("VoA", year),
    paste0(
      year,
      week_text,
      cfb_week,
      "_FBSVoA.parquet"
    )
  )) |>
    left_join(ResumeVoA_df, by = "school") |>
    mutate(Resume_VoA_Rank = dense_rank(desc(ResumeVoA_rating)))

  # FCS_VoA <- FCS_VoA |>
  #   left_join(ResumeVoA_df, by = "school") |>
  #   mutate(Resume_VoA_Rank = dense_rank(desc(ResumeVoA_rating)))

  ### filtering resume top 25 out for table
  ResumeVoATop25 <- FBS_VoA |>
    select(school, ResumeVoA_rating, Resume_VoA_Rank) |>
    filter(Resume_VoA_Rank < 26) |>
    arrange(Resume_VoA_Rank)

  ### full resume VoA, simplified for table
  FinalResumeTable <- FBS_VoA |>
    select(school, ResumeVoA_rating, Resume_VoA_Rank) |>
    arrange(Resume_VoA_Rank)
} else {
  print("no Resume VoA until Week 12!")
}

##### Creating Top 25 and Full Tables Arranged by Resume VoA #####
if (as.integer(cfb_week) > 11) {
  ## Top 25 Table
  # adding title and subtitle
  ResumeVoATop25Table <- ResumeVoATop25 |>
    gt() |> # use 'gt' to make an awesome table...
    gt_theme_espn() |>
    tab_header(
      title = paste(year, week_text, cfb_week, resume_text, VoA_Top25_text), # ...with this title
      subtitle = "Supremely Excellent Yet Salaciously Godlike And Infallibly Magnificent Vortex of Accuracy"
    ) |> # and this subtitle
    ## tab_style(style = cell_fill("bisque"),
    ##           locations = cells_body()) |>  # add fill color to table
    fmt_number(
      # A column (numeric data)
      columns = c(ResumeVoA_rating), # What column variable? FinalVoATop25$VoA_Rating
      decimals = 3 # With four decimal places
    ) |>
    fmt_number(
      # Another column (also numeric data)
      columns = c(Resume_VoA_Rank), # What column variable? FinalVoATop25$VoA_Ranking
      decimals = 0 # I want this column to have zero decimal places
    ) |>
    data_color(
      # Update cell colors, testing different color palettes
      columns = c(ResumeVoA_rating), # ...for dose column
      fn = scales::col_numeric(
        # <- bc it's numeric
        palette = brewer.pal(11, "RdYlGn"), # A color scheme (gradient)
        domain = c(), # Column scale endpoints
        reverse = FALSE
      )
    ) |>
    cols_label(
      ResumeVoA_rating = "Resume VoA Rating",
      Resume_VoA_Rank = "Resume VoA Ranking"
    ) |> # Update labels
    cols_move_to_end(columns = "ResumeVoA_rating") |>
    # cols_hide(c(conference, CFB_Week, VoA_Output)) |>
    tab_footnote(
      footnote = "Table by @gshelor, data from CFB Data API via cfbfastR"
    )

  ### Full 134 teams table
  # adding title and subtitle
  Resume_VoA_Table <- FinalResumeTable |>
    gt() |> # use 'gt' to make an awesome table...
    gt_theme_espn() |>
    tab_header(
      title = paste(year, week_text, cfb_week, resume_text, VoA_text), # ...with this title
      subtitle = "Supremely Excellent Yet Salaciously Godlike And Infallibly Magnificent Vortex of Accuracy"
    ) |> # and this subtitle
    ##tab_style(style = cell_fill("bisque"),
    ##        locations = cells_body()) |>  # add fill color to table
    fmt_number(
      # A column (numeric data)
      columns = c(ResumeVoA_rating), # What column variable? FinalVoATop25$VoA_Rating
      decimals = 3 # With four decimal places
    ) |>
    fmt_number(
      # Another column (also numeric data)
      columns = c(Resume_VoA_Rank), # What column variable? FinalVoATop25$VoA_Ranking
      decimals = 0 # I want this column to have zero decimal places
    ) |>
    data_color(
      # Update cell colors, testing different color palettes
      columns = c(ResumeVoA_rating), # ...for dose column
      fn = scales::col_numeric(
        # <- bc it's numeric
        palette = brewer.pal(11, "RdYlGn"), # A color scheme (gradient)
        domain = c(), # Column scale endpoints
        reverse = FALSE
      )
    ) |>
    cols_label(
      ResumeVoA_rating = "Resume VoA Rating",
      Resume_VoA_Rank = "Resume VoA Rank"
    ) |> # Update labels
    cols_move_to_end(columns = "ResumeVoA_rating") |>
    # cols_hide(c(conference, CFB_Week, VoA_Output)) |>
    tab_footnote(
      footnote = "Table by @gshelor, data from CFB Data API via cfbfastR"
    )
} else if (as.integer(cfb_week) == 20) {
  ## Top 25 Table
  # adding title and subtitle
  ResumeVoATop25Table <- ResumeVoATop25 |>
    gt() |> # use 'gt' to make an awesome table...
    gt_theme_espn() |>
    tab_header(
      title = paste(year, Postseason_text, resume_text, VoA_Top25_text), # ...with this title
      subtitle = "Supremely Excellent Yet Salaciously Godlike And Infallibly Magnificent Vortex of Accuracy"
    ) |> # and this subtitle
    ## tab_style(style = cell_fill("bisque"),
    ##           locations = cells_body()) |>  # add fill color to table
    fmt_number(
      # A column (numeric data)
      columns = c(ResumeVoA_rating), # What column variable? FinalVoATop25$VoA_Rating
      decimals = 3 # With four decimal places
    ) |>
    fmt_number(
      # Another column (also numeric data)
      columns = c(Resume_VoA_Rank), # What column variable? FinalVoATop25$VoA_Ranking
      decimals = 0 # I want this column to have zero decimal places
    ) |>
    data_color(
      # Update cell colors, testing different color palettes
      columns = c(ResumeVoA_rating), # ...for dose column
      fn = scales::col_numeric(
        # <- bc it's numeric
        palette = brewer.pal(11, "RdYlGn"), # A color scheme (gradient)
        domain = c(), # Column scale endpoints
        reverse = FALSE
      )
    ) |>
    cols_label(
      ResumeVoA_rating = "Resume VoA Rating",
      Resume_VoA_Rank = "Resume VoA Ranking"
    ) |> # Update labels
    cols_move_to_end(columns = "ResumeVoA_rating") |>
    # cols_hide(c(conference, CFB_Week, VoA_Output)) |>
    tab_footnote(
      footnote = "Table by @gshelor, data from CFB Data API via cfbfastR"
    )

  ### Full 134 teams table
  ### adding title and subtitle
  Resume_VoA_Table <- FinalResumeTable |>
    gt() |> # use 'gt' to make an awesome table...
    gt_theme_espn() |>
    tab_header(
      title = paste(year, Postseason_text, resume_text, VoA_text), # ...with this title
      subtitle = "Supremely Excellent Yet Salaciously Godlike And Infallibly Magnificent Vortex of Accuracy"
    ) |> # and this subtitle
    ##tab_style(style = cell_fill("bisque"),
    ##        locations = cells_body()) |>  # add fill color to table
    fmt_number(
      # A column (numeric data)
      columns = c(ResumeVoA_rating), # What column variable? FinalVoATop25$VoA_Rating
      decimals = 3 # With four decimal places
    ) |>
    fmt_number(
      # Another column (also numeric data)
      columns = c(Resume_VoA_Rank), # What column variable? FinalVoATop25$VoA_Ranking
      decimals = 0 # I want this column to have zero decimal places
    ) |>
    data_color(
      # Update cell colors, testing different color palettes
      columns = c(ResumeVoA_rating), # ...for dose column
      fn = scales::col_numeric(
        # <- bc it's numeric
        palette = brewer.pal(11, "RdYlGn"), # A color scheme (gradient)
        domain = c(), # Column scale endpoints
        reverse = FALSE
      )
    ) |>
    cols_label(
      ResumeVoA_rating = "Resume VoA Rating",
      Resume_VoA_Rank = "Resume VoA Rank"
    ) |> # Update labels
    cols_move_to_end(columns = "ResumeVoA_rating") |>
    # cols_hide(c(conference, CFB_Week, VoA_Output)) |>
    tab_footnote(
      footnote = "Table by @gshelor, data from CFB Data API via cfbfastR"
    )
} else {
  print("No Resume VoA until Week 12!")
}

# Resume VoA not produced until Week 12
if (as.integer(cfb_week) > 11) {
  ### Resume tables
  ResumeVoATop25Table
  ResumeVoATop25Table |>
    gtsave(
      resumetop25_file_pathway,
      expand = 5,
      path = output_dir
    )
  Resume_VoA_Table
  Resume_VoA_Table |>
    gtsave(
      resumefulltable_file_pathway,
      expand = 5,
      path = output_dir
    )
} else {
  print("No Resume VoA tables until week 12!")
}
