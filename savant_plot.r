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


cat("Generating Savant-style batted ball plot...", sep = "\n")
# READ PNGS and turn them into Grobs
player <- readPNG("images/baseball-png-orange.png")
player_grob <- rasterGrob(player, interpolate = TRUE)
boom <- readPNG("images/Boomers.png")
boom_grob <- rasterGrob(boom, interpolate = TRUE)
bat <- readPNG("images/bat.png")
bat_grob <- rasterGrob(bat, interpolate = TRUE)

# ballparks dataframe
# ballparks <- dbGetQuery(db, "select * from ballpark_dimensions")
ballparks <- read.csv("data/ballpark_dimensions.csv")

t_seq <- seq(0, batted_ball_data_frame$HangTime, length.out = 100)

trajectory <- data.frame(
    t = t_seq,
    x = batted_ball_data_frame$v0x * t_seq,
    y = batted_ball_data_frame$v0y * t_seq - 0.5 * 32.174 * t_seq^2 + batted_ball_data_frame$PlateLocHeight
) %>%
    filter((x <= 300) | (x > 300 & y > 40))

# polygon df for savant style plot: launch angle fan
launch_fan <- data.frame(
    theta = seq(0, batted_ball_data_frame$angle_rad - .05, length.out = 100)
) %>%
    mutate(
        x = cos(theta) * 50,
        y = sin(theta) * 50
    ) %>%
    bind_rows(data.frame(x = 0, y = 0)) # Add origin to close the fan

# polygon df for savant style plot: outfield wall
wall_df <- data.frame(
    x = c(max(trajectory$x) - 40, max(trajectory$x) - 10, max(trajectory$x) - 10, max(trajectory$x) - 40),
    y = c(-27, -27, 30, 20)
)

# df for savant style plot: labels
label_df <- data.frame(
    x = max(trajectory$x),
    y = trajectory$y[trajectory$x == max(trajectory$x)],
    label = paste0(round(batted_ball_data_frame$Distance), " FT")
)

# batted ball trajectory plot
p <-
    ggplot(trajectory, aes(x = x, y = y)) +
    geom_path(aes(color = x), size = 2) +
    scale_color_gradient(low = "#fe8b32", high = "#d82129") +
    geom_point(aes(x = max(x), y = y[nrow(trajectory)]), color = "#d82129", size = 4, pch = 21, fill = "#fe8b70", stroke = 2) +
    geom_point(aes(x = x[y == max(y)], y = max(y)), color = "#fe8b32") +
    geom_segment(
        data = trajectory, aes(x = x[y == max(y)], xend = x[y == max(y)], y = max(y), yend = -20),
        linetype = "dotted", color = "white",
        linewidth = .75
    ) +
    theme_minimal(base_size = 14) +
    theme(panel.grid = element_blank()) +
    xlim(-50, max(trajectory$x + 40)) +
    ylim(-50, max(trajectory$y) + 20) +
    coord_fixed() +
    geom_polygon(data = launch_fan, aes(x = x, y = y), fill = "grey70", color = "white", stroke = 1) +
    geom_polygon(data = wall_df, aes(x = x, y = y), fill = "grey50", color = "white", stroke = 2) +
    annotate("text",
        x = trajectory$x[trajectory$y == max(trajectory$y)],
        y = max(trajectory$y) + 10, size = 4, fontface = "bold",
        label = paste0(round(batted_ball_data_frame$apex_ft), " FT"), color = "white"
    ) +
    annotate("text",
        x = 0, y = batted_ball_data_frame$PlateLocHeight + 12, hjust = -.0, color = "#d82129",
        label = paste0(round(batted_ball_data_frame$ExitSpeed), " mph"),
        size = 5, fontface = "bold", angle = batted_ball_data_frame$Angle
    ) +
    annotate("text",
        x = 60 + 5, y = batted_ball_data_frame$PlateLocHeight + 8,
        label = paste0(round(batted_ball_data_frame$Angle), "º"), color = "white",
        size = 5, fontface = "bold"
    ) +
    geom_text_repel(
        data = label_df, aes(x = x, y = y * 1.2, label = label),
        size = 5, fontface = "bold", color = "white", direction = "y",
    ) +
    theme_ft_rc() +
    theme(
        axis.text.x = element_blank(),
        axis.text.y = element_blank(),
        axis.title.x = element_blank(),
        axis.title.y = element_blank(),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        legend.position = "none"
    ) +
    annotation_custom(player_grob, xmin = -45, xmax = 5, ymin = -60, ymax = 50) +
    geom_segment(
        data = trajectory, aes(x = 0, xend = max(x), y = -27, yend = -27),
        linetype = "solid", color = "grey", linewidth = 1
    )

p

if (batted_ball_data_frame$HomeTeamCode %in% ballparks$HomeTeamCode) {
    bp <- ballparks %>%
        filter(HomeTeamCode == batted_ball_data_frame$HomeTeamCode)
} else {
    bp <- ballparks %>%
        filter(HomeTeamCode == "BOOM")
}

# spray chart plot
p2 <-
    ggplot(batted_ball_data_frame, aes(x = hc_x, y = hc_y)) +
    geom_point() +
    geom_mlb_stadium(
        stadium_ids = "cubs", stadium_transform_coords = TRUE,
        stadium_segments = c("infield_inner", "infield_outer", "foul_lines", "home_plate"),
        color = "#fe8b32", size = .75
    ) +
    theme_void() +
    # coord_fixed() +
    theme(
        legend.position = "bottom",
        # panel.background = element_rect(fill = '#141d26'),
        panel.border = element_blank(),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.text.x = element_blank(),
        axis.ticks.x = element_blank(),
        axis.text.y = element_blank(),
        axis.ticks.y = element_blank()
    ) +
    geom_segment(
        data = bp, aes(x = Start_x, xend = End_x, y = Start_y, yend = End_y),
        inherit.aes = F, color = "#fe8b32", size = .75
    ) +
    geom_curve(
        aes(x = 0, y = -2, xend = hc_x, yend = hc_y),
        curvature = batted_ball_data_frame$curve,
        size = 1,
        alpha = 1,
        color = "#d82129"
    ) +
    emoGG::geom_emoji(
        aes(x = hc_x - curve, y = hc_y),
        emoji = "1f4a5",
        size = .13
    ) +
    emoGG::geom_emoji(
        aes(x = hc_x - curve, y = hc_y),
        emoji = "26be",
        size = .06
    ) +
    coord_equal() +
    labs(title = paste0(unique(bp$Team), " Ballpark")) +
    theme_ft_rc() +
    theme(
        plot.title = element_text(hjust = .5, color = "white", size = 12),
        axis.text.x = element_blank(),
        axis.text.y = element_blank(),
        axis.title.x = element_blank(),
        axis.title.y = element_blank(),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
    )
p2

# k zone plot
p3 <-
    ggplot(batted_ball_data_frame, aes(x = -PlateLocSide, y = PlateLocHeight)) +
    xlim(-1.75, 1.75) +
    ylim(0, 3.75) +
    annotate(
        geom = "text", x = 0, y = 3.7, size = 4,
        label = glue::glue("{batted_ball_data_frame$TaggedPitchType} - {round(batted_ball_data_frame$RelSpeed,1)} mph")
    ) +
    geom_rect(xmin = -.833, xmax = .833, ymin = 1.75, ymax = 3.375, color = "white", alpha = 0, size = 1) +
    geom_segment(data = tonybaseball::home_plate_c_pov, aes(x = x, xend = xend, y = y, yend = yend), size = 1, color = "white") +
    coord_equal() +
    labs(x = "", y = "")
p3

# add bat png grob
if (batted_ball_data_frame$BatterSide == "Right") {
    p3 <- p3 +
        annotation_custom(bat_grob, xmin = -1.75, xmax = -.75, ymin = 1.5, ymax = 3.5) +
        theme(
            legend.position = "bottom", panel.background = element_blank(), panel.border = element_blank(),
            panel.grid.major = element_blank(), panel.grid.minor = element_blank(), axis.text.x = element_blank(),
            axis.ticks.x = element_blank(), axis.text.y = element_blank(), axis.ticks.y = element_blank(),
            plot.title = element_text(hjust = .5, size = 12)
        ) +
        emoGG::geom_emoji(emoji = "1f4a5", size = .12) +
        emoGG::geom_emoji(emoji = "26be", size = .05) +
        theme_ft_rc() +
        theme(
            plot.title = element_text(hjust = .5, color = "white", size = 12),
            axis.text.x = element_blank(),
            axis.text.y = element_blank(),
            axis.title.x = element_blank(),
            axis.title.y = element_blank(),
            panel.grid.major = element_blank(),
            panel.grid.minor = element_blank(),
        )
    p3
} else {
    p3 <- p3 +
        annotation_custom(bat_grob, xmin = 1.75, xmax = .75, ymin = 1.5, ymax = 3.5) +
        theme(
            legend.position = "bottom", panel.background = element_blank(), panel.border = element_blank(),
            panel.grid.major = element_blank(), panel.grid.minor = element_blank(), axis.text.x = element_blank(),
            axis.ticks.x = element_blank(), axis.text.y = element_blank(), axis.ticks.y = element_blank(),
            plot.title = element_text(hjust = .5, size = 12, vjust = -.5)
        ) +
        emoGG::geom_emoji(emoji = "1f4a5", size = .12) +
        emoGG::geom_emoji(emoji = "26be", size = .05) +
        theme_ft_rc() +
        theme(
            plot.title = element_text(hjust = .5, color = "white", size = 12),
            axis.text.x = element_blank(),
            axis.text.y = element_blank(),
            axis.title.x = element_blank(),
            axis.title.y = element_blank(),
            panel.grid.major = element_blank(),
            panel.grid.minor = element_blank(),
        )
}
p3

# adjust margins
p_clean <- p + theme(plot.margin = margin(0, 1, 0, 1)) # top, right, bottom, left
p2_clean <- p2 + theme(plot.margin = margin(-10, 1, 1, 1))
p3_clean <- p3 + theme(plot.margin = margin(-10, 1, 1, 1))

bottom_row <- plot_grid(p2_clean, p3_clean, ncol = 2)

final_plot <- plot_grid(
    p_clean,
    bottom_row,
    ncol = 1,
    rel_heights = c(1, 1) # ,
    # align = "v" #,
    # axis = "lr"
)

final_plot

title <- ggdraw() +
    draw_label(glue::glue("{batted_ball_data_frame$Batter} - HR"), fontface = "bold", size = 18, hjust = 0.5, color = "white")

# Stack title + final_plot
final_plot_with_title <- plot_grid(
    title,
    final_plot,
    nrow = 2,
    rel_heights = c(0.05, 1) # Adjust as needed for title space
)



savant_batted_ball_plot <<- ggdraw(final_plot_with_title) +
    theme(
        plot.background = element_rect(fill = "#252a32", color = NA) # adjust to match theme_ft_rc()
    )

savant_batted_ball_plot
# optional: save plot

cat("Saving Savant Plot", sep = "\n")
ggsave(glue::glue("plot_outputs/{as.character(date)}_{batter}_{bb_num}_savant.jpg"),
    plot = savant_batted_ball_plot,
    width = 12, height = 10, unit = "in", dpi = 80
)

cat("Done: Savant-style batted ball plot!", sep = "\n\n\n")
