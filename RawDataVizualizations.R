library(here)
library(ggplot2)
library(gridExtra)
library(tidyverse)

# check if medians & shoulder_scaled exist; if not, run DataWrangling.R

if (!exists("medians") || !exists("shoulder_scaled")) {
  source(here("scripts", "DataWrangling.R"))
}

# create custom theme for ggplot2 
my_theme <- function() {
  theme_minimal(base_family = "Arial") +
    theme(
      axis.title = element_text(size = 14),
      axis.text = element_text(size = 12),
      plot.title = element_text(size = 16, face = "bold"),
      legend.title = element_text(size = 14),
      legend.text = element_text(size = 12)
    ) +
    # make background white
    theme(panel.background = element_rect(fill = "white"),
          plot.background = element_rect(fill = "white")) +
    # keep only gridlines where there is a major tick mark
    theme(panel.grid.major = element_line(size = 0.5),
          panel.grid.minor = element_blank())
}

# plots for showing normalization process ----

# create a df that is just one single row that is a middle frame of a random single Response.ID

single_frame <- medians %>%
  group_by(Response.ID) %>%
  slice(pmax(1L, floor(n() / 2))) %>%
  ungroup() %>%
  sample_n(1)

# create a plot with: nose_x and nose_y as red points, right_shoulder_x and y and 
# left_shoulder_x and y as red x, dominant_x and dominant_y as red circles

mp_normalized_keypoints <- ggplot(single_frame) +
  #raw points
  geom_point(aes(x = noseX, y = noseY), color = "gray", size = 3) +
  geom_point(aes(x = rshoulderX, y = rshoulderY), color = "gray", shape = 4, size = 3, 
             # make the shape bold face
             stroke = 2
  ) +
  geom_point(aes(x = lshoulderX, y = lshoulderY), color = "gray", shape = 4, size = 3, stroke = 2) +
  geom_point(aes(x = dominant_x, y = dominant_y), color = "gray", shape = 1, size = 3, stroke = 2) +
  xlim(0, 1) + ylim(0, 1) +
  labs(title = "Mediapipe Keypoints",
       x = "X Coordinate",
       y = "Y Coordinate") +
  my_theme() +
  # increase font size for axis labels and title
  theme(    axis.title = element_text(size = 14),
            axis.text = element_text(size = 14),
            plot.title = element_text(size = 14, face = "bold"),
            legend.title = element_text(size = 14),
            legend.text = element_text(size = 14),
            plot.margin = margin(t = 10, r = 30, b = 10, l = 10)  # extra right margin
  ) +
  scale_y_continuous(limits = c(-.25, 1), expand = c(0, 0)) +
  scale_x_continuous(limits = c(0, 1), expand = c(0, 0))
  


#after nose centering
nose_centered_keypoints <- ggplot(single_frame) +
  geom_point(aes(x = centered_nose_x, y = centered_nose_y), 
             color = "gold", size = 3) +
  geom_point(aes(x = centered_right_shoulder_x, y = centered_right_shoulder_y), 
             color = "gold", shape = 4, size = 3, stroke = 2) +
  geom_point(aes(x = centered_left_shoulder_x, y = centered_left_shoulder_y), 
             color = "gold", shape = 4, size = 3, stroke = 2) +
  geom_point(aes(x = centered_dominant_x, y = centered_dominant_y), 
             color = "gold", shape = 1, size = 3, stroke = 2) +
  labs(title = "Keypoints After Nose Centering",
       x = "X Coordinate",
       y = "Y Coordinate") +
  scale_y_continuous( # makes tight layout for y-axis (i.e. gets rid of extra space below 0%)
    limits = c(-.25, 1),
    expand = c(0, 0)
  ) +
  scale_x_continuous( # makes tight layout for x-axis (i.e. gets rid of extra space below 0%)
    limits = c(0, 1),
    expand = c(0, 0)
  ) +
  my_theme() +
  # increase font size for axis labels and title
  theme(    axis.title = element_text(size = 14),
            axis.text = element_text(size = 14),
            plot.title = element_text(size = 14, face = "bold"),
            legend.title = element_text(size = 14),
            legend.text = element_text(size = 14),
            plot.margin = margin(t = 10, r = 30, b = 10, l = 10)  # extra right margin
  )

#after shoulder scaling
shoulder_scaled_keypoints <- ggplot(single_frame) +
  geom_point(aes(x = centered_nose_x, y = centered_nose_y), color = "maroon", size = 3) +
  geom_point(aes(x = scaled_right_shoulder_x, y = scaled_right_shoulder_y), color = "maroon", shape = 4, size = 3, stroke = 2) +
  geom_point(aes(x = scaled_left_shoulder_x, y = scaled_left_shoulder_y), color = "maroon", shape = 4, size = 3, stroke = 2) +
  geom_point(aes(x = normal_dominant_x, y = normal_dominant_y), color = "maroon", shape = 1, size = 3, stroke = 2) +
  xlim(0, 1) + ylim(0, 1) +
  labs(title = "Keypoints After Shoulder Scaling",
       x = "X Coordinate",
       y = "Y Coordinate") +
  scale_y_continuous( # makes tight layout for y-axis (i.e. gets rid of extra space below 0%)
    limits = c(-.25, 1),
    expand = c(0, 0)
  ) +
  scale_x_continuous( # makes tight layout for x-axis (i.e. gets rid of extra space below 0%)
    limits = c(0, 1),
    expand = c(0, 0)
  ) +
  my_theme() +
  # increase font size for axis labels and title
  theme(    axis.title = element_text(size = 14),
            axis.text = element_text(size = 14),
            plot.title = element_text(size = 14, face = "bold"),
            legend.title = element_text(size = 14),
            legend.text = element_text(size = 14),
            plot.margin = margin(t = 10, r = 30, b = 10, l = 10)  # extra right margin
  )

grid.arrange(
  mp_normalized_keypoints, nose_centered_keypoints, shoulder_scaled_keypoints,
  layout_matrix = rbind(c(1, 1, 2, 2),
                        c(NA, 3, 3, NA))
)

# plot contours for MajorLocation

ggplot(shoulder_scaled, aes(x = normal_dominant_x,
                            y = normal_dominant_y,
                            fill = MajorLocation)) +
  stat_density_2d(geom = "polygon",
                  aes(color = MajorLocation),
                  alpha = 0.7,
                  contour = TRUE,
                  bins = 2) +
  scale_fill_manual(values = c(
    "Body" = "black",
    "Head" = "gray",
    "Arm" = "maroon",
    "Hand" = "turquoise",
    "Neutral" = "gold")) +
  scale_color_manual(values = rep("black", 5)) +
  scale_x_continuous(limits = c(0, 0.5)) +
  scale_y_continuous(limits = c(0, 0.5)) +
  coord_fixed() + # ensures that one unit on the x-axis is the same physical length as one unit on the y-axis
  # override x and y axis labels
  labs(title = "Density Contours of Dominant Wrist Coordinates \nby Major Location",
        x = "Wrist X Coordinates",
       y = "Wrist Y Coordinates") +
  # override legend title
  labs(
    fill = "Major Location"
  ) +
  # supress color legend
  guides(color = "none") +
  my_theme() +
  theme(    axis.title = element_text(size = 14),
            axis.text = element_text(size = 14),
            plot.title = element_text(size = 14, face = "bold"),
            legend.title = element_text(size = 14),
            legend.text = element_text(size = 14)
  ) +
  scale_y_continuous( # makes tight layout for y-axis (i.e. gets rid of extra space below 0%)
    limits = c(-.25, 1),
    expand = c(0, 0)
  ) +
  scale_x_continuous( # makes tight layout for x-axis (i.e. gets rid of extra space below 0%)
    limits = c(-.25, 1),
    expand = c(0, 0)
  )


# Response Medians for Arm Signs
# -------------------------------------------------------------------
# Assumes a data frame `responses` with one row per response point and
# these columns (rename below if yours differ):
#   Sign          - sign / item name (one facet per sign)
#   MajorLocation - location category ("Arm", "Body", ...)
#   median_x      - response median X coordinate
#   median_y      - response median Y coordinate
#   Frequency     - z-scored frequency (colour scale)


# --- Column names: edit these to match your data --------------------
responses <- responses %>%
  rename(
    Sign          = Sign,
    MajorLocation = MajorLocation,
    median_x      = median_x,
    median_y      = median_y,
    Frequency     = Frequency
  )

# --- Arm signs only, facets kept in the order they appear in the data
arm_df <- medians %>%
  filter(MajorLocation == "Arm") %>%
  mutate(EntryID = fct_reorder(EntryID, NeighborhoodDensity, .desc = FALSE))

# --- Reference points (no Sign column, so they appear in every panel)
# Red X: median across all responses
overall_median <- medians %>%
  summarise(x = median(response_median_x, na.rm = TRUE),
            y = median(response_median_y, na.rm = TRUE))

# Blue circle: median across Arm responses
arm_median <- arm_df %>%
  summarise(x = median(response_median_x, na.rm = TRUE),
            y = median(response_median_y, na.rm = TRUE))

# --- Plot ------------------------------------------------------------
arm_plot <- ggplot(arm_df, aes(x = response_median_x, y = response_median_y)) +
  geom_point(aes(colour = Frequency), size = 2) +
  geom_point(data = overall_median, aes(x = x, y = y),
             shape = 4, colour = "red", size = 4, stroke = 1.2) +
  geom_point(data = arm_median, aes(x = x, y = y),
             shape = 1, colour = "blue", size = 4, stroke = 1.2) +
  facet_wrap(~ EntryID, ncol = 8) +
  scale_colour_gradient(low = "yellow", high = "darkgreen",
                        name = "Frequency") +
  scale_x_continuous(breaks = seq(0, 0.6, 0.2)) +
  scale_y_continuous(breaks = seq(-0.2, 0.6, 0.2)) +
  coord_cartesian(xlim = c(0, 0.65), ylim = c(-0.2, 0.6)) +
  labs(
    title = "Response Medians for Arm Signs",
    x = "Response Median X Coordinate",
    y = "Response Median Y Coordinate"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    aspect.ratio = 1,
    strip.text   = element_text(size = 9),
    plot.background = element_rect(fill = "white", colour = NA)
  )

arm_plot


