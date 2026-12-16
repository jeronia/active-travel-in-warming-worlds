# ============================================================
# Table 1
# Characterisation of AT under distinct thermal conditions
# ============================================================

library(dplyr)
library(readr)
library(tidyr)

trips <- read_csv(
  "analysis_dataset_green_blue.csv"
)

active_trips <- trips %>%
  filter(
    mode_group %in% c("Walk", "Bike")
  )

daily_heat <- active_trips %>%
  group_by(date) %>%
  summarise(
    max_utci_daily =
      max(utci_daily_max, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    heat = factor(
      case_when(
        max_utci_daily < 26 ~ "No stress",
        max_utci_daily < 32 ~ "Moderate heat stress",
        TRUE ~ "Strong heat stress"
      ),
      levels = c(
        "No stress",
        "Moderate heat stress",
        "Strong heat stress"
      )
    )
  )


daily_active <- active_trips %>%
  left_join(
    daily_heat,
    by = "date"
  ) %>%
  group_by(date, heat) %>%
  summarise(
    
    daily_active_trips = n(),
    
    unique_users =
      n_distinct(user_id),
    
    trip_duration =
      mean(duration_min, na.rm = TRUE),
    
    trip_distance =
      mean(length, na.rm = TRUE) / 1000,
    
    walk_share =
      mean(mode_group == "Walk"),
    
    .groups = "drop"
  )

reported_days <- trips %>%
  distinct(user_id, date)

user_windows <- reported_days %>%
  group_by(user_id) %>%
  summarise(
    first_day = min(date),
    last_day = max(date),
    .groups = "drop"
  )

all_user_days <- user_windows %>%
  rowwise() %>%
  mutate(
    date = list(
      seq(
        first_day,
        last_day,
        by = "day"
      )
    )
  ) %>%
  unnest(date) %>%
  ungroup()

reporting_daily <- all_user_days %>%
  mutate(
    reported =
      interaction(user_id, date) %in%
      interaction(
        reported_days$user_id,
        reported_days$date
      )
  ) %>%
  left_join(
    daily_heat,
    by = "date"
  ) %>%
  group_by(date, heat) %>%
  summarise(
    pct_non_reporting =
      100 * sum(!reported) / n(),
    .groups = "drop"
  )


table1 <- daily_active %>%
  left_join(
    reporting_daily,
    by = c("date", "heat")
  ) %>%
  group_by(heat) %>%
  summarise(
    
    `Days (n)` = n(),
    
    `Average unique users/day (SD)` =
      sprintf(
        "%.1f (%.1f)",
        mean(unique_users),
        sd(unique_users)
      ),
    
    `Average non-reporting (SD)` =
      sprintf(
        "%.1f (%.1f)",
        mean(pct_non_reporting),
        sd(pct_non_reporting)
      ),
    
    `Average daily active trips (SD)` =
      sprintf(
        "%.1f (%.1f)",
        mean(daily_active_trips),
        sd(daily_active_trips)
      ),
    
    `Average trip duration (min) (SD)` =
      sprintf(
        "%.1f (%.1f)",
        mean(trip_duration),
        sd(trip_duration)
      ),
    
    `Average trip distance (km) (SD)` =
      sprintf(
        "%.2f (%.2f)",
        mean(trip_distance),
        sd(trip_distance)
      ),
    
    `Average share of walking trips` =
      sprintf(
        "%.1f%% (%.1f)",
        100 * mean(walk_share),
        100 * sd(walk_share)
      ),
    
    .groups = "drop"
  )

table1

pairwise_trips <- pairwise.wilcox.test(
  daily_active$daily_active_trips,
  daily_active$heat,
  p.adjust.method = "holm"
)

pairwise_duration <- pairwise.wilcox.test(
  daily_active$trip_duration,
  daily_active$heat,
  p.adjust.method = "holm"
)

pairwise_distance <- pairwise.wilcox.test(
  daily_active$trip_distance,
  daily_active$heat,
  p.adjust.method = "holm"
)

pairwise_walk_share <- pairwise.wilcox.test(
  daily_active$walk_share,
  daily_active$heat,
  p.adjust.method = "holm"
)

pairwise_nonreporting <- pairwise.wilcox.test(
  reporting_daily$pct_non_reporting,
  reporting_daily$heat,
  p.adjust.method = "holm"
)


# ============================================================
# Figure 1
# Distribution of daily AT frequency at each UTCI value
# ============================================================

library(dplyr)
library(readr)
library(ggplot2)
library(ggbeeswarm)

daily_active <- trips %>%
  filter(
    mode_group %in% c("Walk", "Bike")
  ) %>%
  group_by(date, utci_daily_max) %>%
  summarise(
    active_trips = n(),
    .groups = "drop"
  ) %>%
  mutate(
    utci_bin = 2 * floor(utci_max / 2),
    
    heat = case_when(
      utci_bin < 26 ~ "No stress",
      utci_bin < 32 ~ "Moderate heat stress",
      TRUE ~ "Strong heat stress"
    )
  )

utci_levels <- sort(
  unique(daily_active$utci_bin)
)

pos_26 <- match(
  26,
  utci_levels
)

pos_32 <- match(
  32,
  utci_levels
)

n_labels <- daily_active %>%
  count(utci_bin)

y_bracket <- max(
  daily_active$active_trips,
  na.rm = TRUE
) * 1.15

fig1 <- ggplot(
  daily_active,
  aes(
    x = factor(utci_bin),
    y = active_trips
  )
) +
  
  geom_violin(
    fill = NA,
    colour = "black",
    linewidth = 0.6,
    trim = FALSE
  ) +
  
  geom_quasirandom(
    aes(colour = heat),
    width = 0.35,
    alpha = 0.7,
    size = 2.5
  ) +
  
  geom_boxplot(
    width = 0.08,
    fill = NA,
    colour = "black",
    outlier.shape = NA
  ) +
  
  stat_summary(
    fun = mean,
    geom = "point",
    colour = "#bf616a",
    size = 4
  ) +
  
  annotate(
    "segment",
    x = 1,
    xend = pos_26 - 0.5,
    y = y_bracket,
    yend = y_bracket
  ) +
  
  annotate(
    "segment",
    x = pos_26,
    xend = pos_32 - 0.5,
    y = y_bracket,
    yend = y_bracket
  ) +
  
  annotate(
    "segment",
    x = pos_32,
    xend = length(utci_levels),
    y = y_bracket,
    yend = y_bracket
  ) +
  
  annotate(
    "text",
    x = mean(c(1, pos_26 - 0.5)),
    y = y_bracket * 1.03,
    label = "No stress"
  ) +
  
  annotate(
    "text",
    x = mean(c(pos_26 + 0.5, pos_32 - 0.5)),
    y = y_bracket * 1.03,
    label = "Moderate heat stress"
  ) +
  
  annotate(
    "text",
    x = mean(c(pos_32 + 0.5, length(utci_levels))),
    y = y_bracket * 1.03,
    label = "Strong heat stress"
  ) +
  
  scale_color_manual(
    values = c(
      "No stress" = "#7F7F7F",
      "Moderate heat stress" = "#ebcb8b",
      "Strong heat stress" = "#d08770"
    )
  ) +
  
  scale_x_discrete(
    labels = function(x) {
      
      n <- n_labels$n[
        match(
          as.numeric(x),
          n_labels$utci_bin
        )
      ]
      
      paste0(
        x,
        "\n(n = ",
        n,
        ")"
      )
    }
  ) +
  
  labs(
    x = "Daily maximum UTCI (°C)",
    y = "Daily active travel trips"
  ) +
  
  theme_minimal(base_size = 12) +
  
  theme(
    legend.position = "none",
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank()
  )

ggsave(
  "Figure1.png",
  fig1,
  width = 12,
  height = 5,
  units = "in",  dpi = 600
)
# ============================================================
# Figure 2
# Mediation model results testing the effects of strong thermal stress on AT frequency and adaptive behaviours
# ============================================================

library(DiagrammeR)

grViz("

digraph Frequency {

graph[
  layout = dot
  rankdir = TB
]

node[
  shape = box
  style = rounded
  color = '#666666'
  penwidth = 1
  fillcolor = white
  fontname = Helvetica
  fontsize = 12
]

Heat [label='Strong Heat']

Green [
label = <
<B>Green exposure</B>
<BR/>
<FONT COLOR='#666666' POINT-SIZE='10'>
Indirect effect = 0.004
</FONT>
>
]

Blue [
label = <
<B>Blue exposure</B>
<BR/>
<FONT COLOR='#666666' POINT-SIZE='10'>
Indirect effect = 0.008
</FONT>
>
]

Cool [
label = <
<B>Cool hours</B>
<BR/>
<FONT COLOR='#666666' POINT-SIZE='10'>
Indirect effect = -0.004
</FONT>
>
]

Distance [
label = <
<B>Travel distance</B>
<BR/>
<FONT COLOR='#666666' POINT-SIZE='10'>
Indirect effect = 0.015
</FONT>
>
]

Car [
label = <
<B>Car trips</B>
<BR/>
<FONT COLOR='#999999' POINT-SIZE='10'>
Indirect effect = -0.003
</FONT>
>
]

Transit [
label = <
<B>Transit trips</B>
<BR/>
<FONT COLOR='#999999' POINT-SIZE='10'>
Indirect effect = 0.001
</FONT>
>
]

Outcome [
label = <
<B>Active travel frequency</B>
>
penwidth = 1.5
]

# --------------------
# Heat -> mediators
# --------------------

Heat -> Green [
label='β = 0.07'
color='#1B9E77'
fontcolor='black'
penwidth=2.5
]

Heat -> Blue [
label='β = 0.09'
color='#1B9E77'
fontcolor='black'
penwidth=3
]

Heat -> Cool [
label='β = 0.02'
color='#1B9E77'
fontcolor='black'
penwidth=2
]

Heat -> Distance [
label='β = 0.05'
color='#1B9E77'
fontcolor='black'
penwidth=2.5
]

Heat -> Car [
label='β = 0.03'
color='#999999'
fontcolor='black'
style='dashed'
penwidth=1.5
]

Heat -> Transit [
label='β = -0.02'
color='#999999'
fontcolor='black'
style='dashed'
penwidth=1.5
]

# --------------------
# Mediators -> outcome
# --------------------

Green -> Outcome [
label='β = 0.05'
color='#1B9E77'
fontcolor='black'
penwidth=2
]

Blue -> Outcome [
label='β = 0.08'
color='#1B9E77'
fontcolor='black'
penwidth=2.5
]

Cool -> Outcome [
label='β = -0.19'
color='#D95F02'
fontcolor='black'
penwidth=3
]

Distance -> Outcome [
label='β = 0.29'
color='#1B9E77'
fontcolor='black'
penwidth=4
]

Car -> Outcome [
label='β = -0.08'
color='#D95F02'
fontcolor='black'
penwidth=2
]

Transit -> Outcome [
label='β = -0.07'
color='#D95F02'
fontcolor='black'
penwidth=2
]

{
rank=same
Green Blue Cool Distance Car Transit
}

}

")

# ============================================================
# Figure 3
# Mediation model results testing the effects of strong thermal stress on AT duration and adaptive behaviours
# ============================================================

grViz("

digraph Duration {

graph[
  layout = dot
  rankdir = TB
]

node[
  shape = box
  style = rounded
  color = '#666666'
  penwidth = 1
  fillcolor = white
  fontname = Helvetica
  fontsize = 12
]

Heat [label='Strong Heat']

Green [
label = <
<B>Green exposure</B>
<BR/>
<FONT COLOR='#666666' POINT-SIZE='10'>
Indirect effect = 0.021
</FONT>
>
]

Blue [
label = <
<B>Blue exposure</B>
<BR/>
<FONT COLOR='#666666' POINT-SIZE='10'>
Indirect effect = 0.013
</FONT>
>
]

Cool [
label = <
<B>Cool hours</B>
<BR/>
<FONT COLOR='#666666' POINT-SIZE='10'>
Indirect effect = -0.004
</FONT>
>
]

Car [
label = <
<B>Car trips</B>
<BR/>
<FONT COLOR='#999999' POINT-SIZE='10'>
Indirect effect = -0.003
</FONT>
>
]

Transit [
label = <
<B>Transit trips</B>
<BR/>
<FONT COLOR='#999999' POINT-SIZE='10'>
Indirect effect = -0.004
</FONT>
>
]

Outcome [
label = <
<B>Active travel duration</B>
>
penwidth = 1.5
]

# --------------------
# Heat -> mediators
# --------------------

Heat -> Green [
label='β = 0.07'
color='#1B9E77'
fontcolor='black'
penwidth=2.5
]

Heat -> Blue [
label='β = 0.09'
color='#1B9E77'
fontcolor='black'
penwidth=3
]

Heat -> Cool [
label='β = 0.02'
color='#1B9E77'
fontcolor='black'
penwidth=2
]

Heat -> Car [
label='β = 0.03'
color='#999999'
fontcolor='black'
style='dashed'
penwidth=1.5
]

Heat -> Transit [
label='β = -0.02'
color='#999999'
fontcolor='black'
style='dashed'
penwidth=1.5
]

# --------------------
# Direct effect
# --------------------

Heat -> Outcome [
label='β = 0.03'
color='#1B9E77'
fontcolor='black'
penwidth=2.5
]

# --------------------
# Mediators -> outcome
# --------------------

Green -> Outcome [
label='β = 0.30'
color='#1B9E77'
fontcolor='black'
penwidth=4
]

Blue -> Outcome [
label='β = 0.14'
color='#1B9E77'
fontcolor='black'
penwidth=3
]

Cool -> Outcome [
label='β = -0.18'
color='#D95F02'
fontcolor='black'
penwidth=3
]

Car -> Outcome [
label='β = -0.09'
color='#D95F02'
fontcolor='black'
penwidth=2
]

Transit -> Outcome [
label='β = 0.24'
color='#1B9E77'
fontcolor='black'
penwidth=3
]

{
rank=same
Green Blue Cool Car Transit
}

}

")

# ============================================================
# Figure 4
# Effects of one-standard-deviation increase in the mediators on daily AT frequency and duration
# ============================================================

library(brms)

frequency_results_sd <- readRDS("frequency_results_sd.rds")
duration_results_sd <- readRDS("duration_results_sd.rds")


mediator_order <- rev(c(
  "Green exposure",
  "Blue exposure",
  "Cool-hour adaptation",
  "Car trips",
  "Transit trips",
  "Travel distance"
))

frequency_results_sd <- frequency_results_sd %>%
  mutate(
    Mediator = factor(
      Mediator,
      levels = mediator_order
    ),
    Direction = ifelse(
      Estimate > 0,
      "Positive",
      "Negative"
    )
  )

duration_results_sd <- duration_results_sd %>%
  mutate(
    Mediator = factor(
      Mediator,
      levels = mediator_order
    ),
    Direction = ifelse(
      Estimate > 0,
      "Positive",
      "Negative"
    )
  )

make_counterfactual_plot <- function(
    data,
    xlab,
    ylab
){
  
  ggplot(
    data,
    aes(
      x = Estimate,
      y = Mediator
    )
  ) +
    
    geom_vline(
      xintercept = 0,
      colour = "grey50",
      linetype = "dashed",
      linewidth = 0.7
    ) +
    
    geom_errorbarh(
      aes(
        xmin = Low,
        xmax = High
      ),
      height = .15,
      linewidth = .8,
      colour = "black"
    ) +
    
    geom_point(
      aes(fill = Direction),
      shape = 21,
      size = 5,
      colour = "black",
      stroke = .8
    ) +
    
    scale_fill_manual(
      values = c(
        "Positive" = "#1B9E77",
        "Negative" = "#D95F02"
      ),
      guide = "none"
    ) +
    
    labs(
      x = xlab,
      y = NULL
    ) +
    
    theme(
      
      text = element_text(
        size = 14,
        color = "black"
      ),
      
      axis.text = element_text(
        size = 12,
        color = "black"
      ),
      
      axis.title = element_text(
        size = 14,
        face = "bold"
      ),
      
      axis.ticks = element_blank(),
      
      axis.line = element_line(
        colour = "grey50"
      ),
      
      panel.grid.major.y = element_blank(),
      
      panel.grid.major.x = element_line(
        color = "#d0d0d0",
        linetype = "dashed"
      ),
      
      panel.grid.minor = element_blank(),
      
      panel.background = element_rect(
        fill = "white",
        color = "white"
      ),
      
      plot.background = element_rect(
        fill = "white",
        color = "white"
      ),
      
      legend.position = "none"
    )
  
}


frequency_plot <- make_counterfactual_plot(
  frequency_results_sd,
  xlab = "trips/day",
  ylab= 'One-standard-deviation increase in mediator'
)


duration_plot <- make_counterfactual_plot(
  duration_results_sd,
  xlab = "min/day",
  ylab= 'One-standard-deviation increase in mediator'
)

ggsave(
  "Fig4a.png",
  frequency_plot,
  width = 8,
  height = 4.5,
  dpi = 600,
  bg = "white"
)

ggsave(
  "Fig4b.png",
  duration_plot,
  width = 8,
  height = 4.5,
  dpi = 600,
  bg = "white"
)


# ============================================================
# Figure 5
# AT differences among sociodemographic groups under thermal stress
# ============================================================

library(brms)
library(patchwork)

pred_freq <- readRDS("pred_freq.rds")
pred_time <- readRDS("pred_time.rds")

pd <- position_dodge(width = 0.5)

plot_fun <- function(dat, ylab, ymin, strip = TRUE){
  
  ggplot(
    dat,
    aes(
      x = category,
      y = estimate,
      colour = heat
    )
  ) +
    
    geom_errorbar(
      aes(
        ymin = conf.low,
        ymax = conf.high,
        colour = heat,
        group = heat
      ),
      position = pd,
      width = 0.12,
      linewidth = 0.8
    ) +
    
    geom_point(
      aes(
        colour = heat,
        group = heat
      ),
      position = pd,
      size = 4,
      alpha = 0.8
    ) +
    
    facet_wrap(
      ~ moderator,
      scales = "free_x",
      nrow = 1
    ) +
    
    scale_colour_manual(
      values = c(
        "No stress" = "#7F7F7F",
        "Moderate heat stress" = "#ebcb8b",
        "Strong heat stress" = "#d08770"
      )
    ) +
    
    scale_y_continuous(
      limits = c(ymin, NA),
      expand = expansion(mult = c(0, 0.05))
    ) +
    
    labs(
      x = NULL,
      y = ylab,
      colour = NULL
    ) +
    
    theme(
      text = element_text(size = 14, color = "black"),
      axis.text = element_text(size = 12, color = "black"),
      axis.text.x = element_text(angle = 45, hjust = 1),
      axis.title = element_text(size = 14, face = "bold"),
      axis.ticks = element_blank(),
      axis.line = element_line(colour = "grey50"),
      panel.grid = element_line(color = "#d0d0d0"),
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank(),
      panel.grid.major.y = element_line(linetype = "dashed"),
      panel.background = element_rect(fill = "white", color = "white"),
      plot.background = element_rect(fill = "white", color = "white"),
      strip.background = element_blank(),
      strip.text = if(strip)
        element_text(size = 14, face = "bold")
      else
        element_blank(),
      legend.position = "bottom"
    )
}

plt <- plot_fun(
  pred_freq,
  "Predicted AT frequency (trips/day)",
  ymin = 1.5,
  strip = TRUE
)

plt_time <- plot_fun(
  pred_time,
  "Predicted AT time (min/day)",
  ymin = 15,
  strip = FALSE
)


combined_plot <- plt / plt_time +
  plot_layout(ncol = 1, guides = "collect") &
  theme(
    legend.position = "bottom"
  )
combined_plot

ggsave(
  filename = "Fig5.png",
  plot = combined_plot,
  width = 12,
  height = 10,
  units = "in",
  dpi = 600,
  bg = "white"
)



# ============================================================
# Figure 6
# Scheme of mediation models without moderator effects (top) and with moderators (bottom)
# ============================================================

grViz("

digraph Mediation {

graph[
  layout = dot
  rankdir = TB
]

node[
  shape = box
  style = rounded
  color = '#666666'
  penwidth = 1
  fillcolor = white
  fontname = Helvetica
  fontsize = 12
]

Heat [
  label = 'Heat exposure'
]

Green [
  label = 'Green exposure'
]

Blue [
  label = 'Blue exposure'
]

Cool [
  label = 'Cool-hour adaptation'
]

Car [
  label = 'Car trips'
]

Transit [
  label = 'Transit trips'
]

Distance [
  label = 'Travel distance'
]

Outcome [
  label = 'Active travel
(frequency or duration)'
  penwidth = 1.5
]

Heat -> Green
Heat -> Blue
Heat -> Cool
Heat -> Car
Heat -> Transit
Heat -> Distance

Green -> Outcome
Blue -> Outcome
Cool -> Outcome
Car -> Outcome
Transit -> Outcome
Distance -> Outcome

Heat -> Outcome [
  label = 'Direct effect'
]

{rank=same Green Blue Cool Car Transit Distance}

}

")


grViz("

digraph ModeratedMediation {

graph[
  layout = dot
  rankdir = TB
]

node[
  shape = box
  style = rounded
  color = '#666666'
  penwidth = 1
  fillcolor = white
  fontname = Helvetica
  fontsize = 12
]

Moderators [
label='Moderators

Gender
Age
Income
Work/study'
]

Heat [
label='Heat exposure'
]

Green [label='Green exposure']
Blue [label='Blue exposure']
Cool [label='Cool-hour adaptation']
Car [label='Car trips']
Transit [label='Transit trips']
Distance [label='Travel distance']

Outcome [
label='Active travel
(frequency or duration)'
penwidth=1.5
]

# Moderation of a-paths

Moderators -> Green [
style=dashed
color='#999999'
]

Moderators -> Blue [
style=dashed
color='#999999'
]

Moderators -> Cool [
style=dashed
color='#999999'
]

Moderators -> Car [
style=dashed
color='#999999'
]

Moderators -> Transit [
style=dashed
color='#999999'
]

Moderators -> Distance [
style=dashed
color='#999999'
]

# Moderation of direct effect

Moderators -> Outcome [
style=dashed
color='#999999'
]

# a-paths

Heat -> Green
Heat -> Blue
Heat -> Cool
Heat -> Car
Heat -> Transit
Heat -> Distance

# b-paths

Green -> Outcome
Blue -> Outcome
Cool -> Outcome
Car -> Outcome
Transit -> Outcome
Distance -> Outcome

# direct effect shown on right

Heat -> Outcome [
label='Direct effect'
]

{rank=same Green Blue Cool Car Transit Distance}

}

")