library(emojifont)
library(DBI)
library(RSQLite)
library(grid)
library(gridExtra)
library(png)
library(cowplot)
library(hrbrthemes)
library(tidyverse)
library(ggrepel)
library(sf)
library(GeomMLBStadiums)

# db <- dbConnect(SQLite(), "C:/Users/tdmed/OneDrive/_Trackman/frontier_league.sqlite")

# custom function
trackman_pitch_type_recode <- function(data) {
  data <- data %>%
    mutate(TaggedPitchType = dplyr::recode(TaggedPitchType,
      Fastball = "FB", FourSeamFastBall = "4S", TwoSeamFastBall = "2S", Sinker = "SI",
      Cutter = "CT", Curveball = "CB", Slider = "SL", Sweeper = "SW", Slurve = "SLV",
      Changeup = "CH", ChangeUp = "CH", Splitter = "SPL", Knuckleball = "KN",
      Other = "OT"
    ))

  return(data)
}

custom_bb_df <- data.frame(
  Batter = "Anthony Calarco",
  BatterSide = "Left",
  PlayResult = "HR",
  PlateLocSide = -4 / 12, # from pitcher POV, positive towards RHH, negative towards LHH
  PlateLocHeight = 3 + (7 / 12),
  ExitSpeed = 105,
  Angle = 35.25, # launch angle
  Distance = 372.33,
  Bearing = 40.72, # negative towards LF, positive towards RF
  HangTime = 6,
  HomeTeamCode = "EVA", # for this example, needs to be one of the home team codes in teams csv
  TaggedPitchType = "SW",
  RelSpeed = 80,
  bb_num = 1,
  Date = as.character(Sys.Date())
) %>%
  mutate(
    PlateLocSide = -PlateLocSide # flip PlateLocSide to be from Hitter POV
  )

# transform batted ball data frame
batted_ball_data_frame <- custom_bb_df %>%
  mutate(
    Direction = Bearing,
    apex_ft = (ExitSpeed * 0.44704 * sin(Angle * pi / 180) * (HangTime / 2) -
      0.5 * 9.81 * (HangTime / 2)^2) * 3.28084,
    curve = as.numeric((Direction - Bearing) / 80),
    hc_x = sin(Bearing * pi / 180) * Distance,
    hc_y = cos(Bearing * pi / 180) * Distance
  ) %>%
  mutate(
    mph_to_fts = 1.46667,
    g = 32.174,
    angle_rad = Angle * pi / 180,
    v0 = ExitSpeed * mph_to_fts,
    v0x = v0 * cos(angle_rad),
    v0y = v0 * sin(angle_rad),
  ) %>%
  st_as_sf(coords = c("hc_x", "hc_y"), crs = NA_crs_, remove = F)

pitch_no <- batted_ball_data_frame$bb_num
batter <- batted_ball_data_frame$Batter
batterside <- batted_ball_data_frame$BatterSide
play_result <- batted_ball_data_frame$PlayResult
ev <- round(batted_ball_data_frame$ExitSpeed, 1)
la <- round(batted_ball_data_frame$Angle)
distance <- round(batted_ball_data_frame$Distance, 1)
bearing <- batted_ball_data_frame$Bearing
hangtime <- batted_ball_data_frame$HangTime
hometeamcode <- batted_ball_data_frame$HomeTeamCode
pitchtype <- batted_ball_data_frame$TaggedPitchType
pitchvelo <- batted_ball_data_frame$RelSpeed
bb_num <- batted_ball_data_frame$bb_num
date <- batted_ball_data_frame$date
hc_x <- batted_ball_data_frame$hc_x
hc_y <- batted_ball_data_frame$hc_y
apex_ft <- round(batted_ball_data_frame$apex_ft)
curve <- batted_ball_data_frame$curve




cat("Generating Mash or Pass plot...", sep = "\n")

baseball_image <- grid::rasterGrob(png::readPNG("images/baseball.png"), interpolate = TRUE)
checkmark <- grid::rasterGrob(png::readPNG("images/green_check.png"), interpolate = TRUE)
red_x <- grid::rasterGrob(png::readPNG("images/red_x.png"), interpolate = TRUE)

# teams dataframe
teams <- read.csv("data/team_info.csv")

# ballpark wall dimensions
wall_df <- read.csv("data/ballpark_dimensions.csv") %>%
  mutate(HomeTeamCode = teams$Location[match(HomeTeamCode, teams$bats_team_code)])

# unique ballparks around the league
parks <- unique(wall_df$HomeTeamCode)

# empty df
result <- data.frame()

# checks if the batted ball location is beyond the outfield wall in each park
for (park in parks) {
  wall_pts <- wall_df %>%
    filter(HomeTeamCode == park) %>%
    arrange(Bearing) %>%
    transmute(x = End_x, y = End_y)

  wall_pts2 <- wall_pts %>%
    # these add rows are to 'enclose' the playing field.
    add_row(x = min(wall_pts$x) - 50, y = wall_pts$y[which.min(wall_pts$x)]) %>%
    add_row(x = max(wall_pts$x) + 50, y = wall_pts$y[which.max(wall_pts$x)]) %>%
    add_row(x = min(wall_pts$x) - 51, y = -30) %>%
    add_row(x = max(wall_pts$x) + 51, y = -30) %>%
    arrange(x)

  wall_pts_closed <- bind_rows(wall_pts2, wall_pts2[1, ])

  wall_poly <- st_polygon(list(as.matrix(wall_pts_closed))) %>%
    st_sfc(crs = NA_crs_)

  temp <- batted_ball_data_frame %>%
    mutate(
      is_inside = st_within(geometry, wall_poly, sparse = FALSE)[, 1],
      !!park := !is_inside # <- create a column named after the park
    ) %>%
    st_drop_geometry() %>%
    dplyr::select(hc_x, hc_y, HomeTeamCode, 28)

  if (nrow(result) > 0) {
    result <- result %>%
      left_join(temp %>% select(-HomeTeamCode), by = c("hc_x", "hc_y"))
  } else {
    result <- temp
  }
}


all_hr <<- result

team_cols <- colnames(all_hr)[4:ncol(all_hr)] # adjust if needed; takes only the team name columns

# team_code <- colnames(all_hr)[13]
plot_list <- list()

for (team_code in team_cols) {
  # individual ballpark / batted ball
  ind_bip <- all_hr %>%
    mutate(HomeTeamCode = team_code)

  # read the team's logo
  logo_path <- glue::glue("images/frontier_league_logos/{team_code}.png")

  img <- png::readPNG(logo_path)

  # change the alpha of the image
  if (dim(img)[3] == 4) {
    img[, , 4] <- img[, , 4] * 0.65
  } else {
    # If no alpha channel, add one
    alpha_channel <- array(0.65, dim = dim(img)[1:2])
    img <- abind::abind(img, alpha_channel, along = 3)
  }
  team_pic <- rasterGrob(img, interpolate = TRUE, gp = gpar(alpha = 0.65))

  # change color based on if it was a HR or not
  strip_color <- ifelse(ind_bip[[team_code]] == T, "#58B748", "#FF7474")

  max_hcy <- ifelse(ind_bip$hc_y <= 400, 415, ind_bip$hc_y + 15)

  # teams primary color
  team_primary_color <- teams$color1[match(team_code, teams$Location)]

  # plot
  mash_plot <- ggplot() +
    geom_mlb_stadium(
      stadium_ids = "cubs",
      stadium_transform_coords = TRUE,
      stadium_segments = c("home_plate", "foul_lines", "infield_outer", "infield_inner"),
      size = 1,
      color = team_primary_color
    ) +
    hrbrthemes::theme_ft_rc(base_size = 14, base_family = "", plot_margin = margin(0, 0, 0, 0)) +
    facet_wrap(~HomeTeamCode) +
    theme(
      legend.position = "none",
      strip.text = element_text(size = 15, color = strip_color, hjust = .5, face = "bold"),
      axis.text.x = element_blank(),
      axis.text.y = element_blank(),
      axis.title.x = element_blank(),
      axis.title.y = element_blank(),
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank(),
    ) +
    annotation_custom(team_pic, xmin = -100, xmax = 100, ymin = 350, ymax = 150) +
    geom_segment(
      data = wall_df %>% filter(HomeTeamCode == team_code),
      aes(x = Start_x, xend = End_x, y = Start_y, yend = End_y),
      color = team_primary_color, size = 2, inherit.aes = FALSE
    ) +
    geom_segment(aes(x = 0, xend = ind_bip$hc_x, y = -5, yend = ind_bip$hc_y), color = strip_color, size = 1, inherit.aes = F) +
    coord_equal() +
    ylim(-35, max_hcy) +
    xlim(-300, 300)

  mash_plot

  # custom annotation for green check emoji if a HR, or red x emoji if not a HR
  if (ind_bip[team_code] == T) {
    mash_plot <- mash_plot +
      annotation_custom(checkmark,
        xmin = ind_bip$hc_x - 30, xmax = ind_bip$hc_x + 30,
        ymin = ind_bip$hc_y - 30, ymax = ind_bip$hc_y + 30
      )
  } else {
    mash_plot <- mash_plot +
      annotation_custom(red_x,
        xmin = ind_bip$hc_x - 30, xmax = ind_bip$hc_x + 30,
        ymin = ind_bip$hc_y - 30, ymax = ind_bip$hc_y + 30
      )
  }
  mash_plot
  plot_list[[team_code]] <- mash_plot
}

# number of parks it would be a HR
mashes <- sum(all_hr[1, 4:ncol(all_hr)] == "TRUE", na.rm = TRUE)
# batted ball metrics for title
mash_metrics <<- glue::glue("\n{play_result} || EV: {round(ev,1)} mph || LA: {round(la)}° || proj Dist: {round(distance,1)} ft. || Spray: {round(bearing)}°")
# batter name
p_title <- glue::glue("\n{batter}")
p_subtitle <- glue::glue("This batted ball would be a Home Run in {mashes} ballparks.")
# final mash or pass
mash_pass <- if (mashes >= 9) {
  glue::glue("\n{mashes}/18, would mash")
} else {
  glue::glue("\n{mashes}/18, would not mash")
}
# print(mash_metrics)

# Combine all plots into a grid (adjust ncol as needed)
# LONG vertical plot
mash_or_pass_long <<-
  cowplot::ggdraw() +
  cowplot::draw_label(label = "\nMASH or PASS?", fontface = "bold", size = 24, x = 0.5, y = 1, hjust = 0.5, color = "white") +
  cowplot::draw_label(label = p_title, fontface = "bold", size = 20, x = 0.5, y = .96, hjust = 0.5, color = "white") +
  cowplot::draw_label(mash_metrics, size = 14, x = 0.5, y = 0.94, hjust = 0.5, color = "white") +
  cowplot::draw_label(p_subtitle, size = 14, x = 0.5, y = 0.92, hjust = 0.5, color = "white") +
  cowplot::draw_label(mash_pass, fontface = "bold", size = 14, x = 0.5, y = .9, hjust = 0.5, color = "white") +
  cowplot::draw_plot(cowplot::plot_grid(plotlist = plot_list, ncol = 3, nrow = 6), y = 0.03, height = 0.86) +
  cowplot::draw_label("*Does not take into account wall height", fontface = "bold", size = 10, x = 0.5, y = .02, hjust = 0.5, color = "white") +
  cowplot::draw_label("Tony Medina | @tony_baseball_", fontface = "bold", size = 10, x = 0.5, y = .01, hjust = 0.5, color = "white") +
  theme(
    plot.background = element_rect(fill = "#252a32", color = NA) # adjust to match theme_ft_rc()
  )

mash_or_pass_long

# WIDE horizontal plot
mash_or_pass_wide <<-
  cowplot::ggdraw() +
  cowplot::draw_label(label = "\nMASH or PASS?", fontface = "bold", size = 24, x = 0.5, y = 1, hjust = 0.5, color = "white") +
  cowplot::draw_label(label = p_title, fontface = "bold", size = 20, x = 0.5, y = .93, hjust = 0.5, color = "white") +
  cowplot::draw_label(mash_metrics, size = 14, x = 0.5, y = .89, hjust = 0.5, color = "white") +
  cowplot::draw_label(p_subtitle, size = 14, x = 0.5, y = 0.87, hjust = 0.5, color = "white") +
  cowplot::draw_label(mash_pass, fontface = "bold", size = 14, x = 0.5, y = .85, hjust = 0.5, color = "white") +
  cowplot::draw_plot(cowplot::plot_grid(plotlist = plot_list, ncol = 6, nrow = 3), y = 0.03, height = 0.81) +
  cowplot::draw_label("*Does not take into account wall height", fontface = "bold", size = 10, x = 0.5, y = .02, hjust = 0.5, color = "white") +
  cowplot::draw_label("Tony Medina | @tony_baseball_", fontface = "bold", size = 10, x = 0.5, y = .01, hjust = 0.5, color = "white") +
  theme(
    plot.background = element_rect(fill = "#252a32", color = NA) # adjust to match theme_ft_rc()
  )

mash_or_pass_wide

# optional save plot
cat("Saving Mash or Pass wide plot...", sep = "\n")

ggsave(
  plot = mash_or_pass_wide,
  filename = glue::glue("plot_outputs/{as.character(date)}_{batter}_{pitch_no}_mash.jpg"),
  width = 14, height = 8, dpi = 100, units = "in"
)

cat("Saving Mash or Pass long plot...", sep = "\n")

ggsave(
  plot = mash_or_pass_long,
  filename = glue::glue("plot_outputs/{as.character(date)}_{batter}_{pitch_no}_mash.jpg"),
  width = 7, height = 14, dpi = 100, units = "in"
)
