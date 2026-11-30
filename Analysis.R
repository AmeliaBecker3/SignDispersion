library(ggplot2)
library(dplyr)
library(tidyr)
library(data.table)
library(lme4)
library(lmerTest)
library(car)
library(ggeffects)
library(marginaleffects)
library(mgcv)
library(here)
library(sjPlot)
library(gam)

# create custom theme for ggplot2 
my_theme <- function() {
  theme_minimal() +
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

# if medians.csv exists, load it; otherwise run DataWrangling.R

if (exists("medians")) {
  normalized <- medians
  message("Loaded existing dataframe")
} else {
  source(here("DataWrangling.R"))
  message("Ran wrangling script")
}

# Study 1 ----

Study1_df <- medians

# scale ND and session prompt number
Study1_df <- Study1_df %>%
  mutate(
    NeighborhoodDensity = (NeighborhoodDensity - mean(NeighborhoodDensity, na.rm = TRUE)) / 
      sd(NeighborhoodDensity, na.rm = TRUE),
    SessionPromptNumber = (Session.Prompt.Number - mean(Session.Prompt.Number, na.rm = TRUE)) / 
      sd(Session.Prompt.Number, na.rm = TRUE)
  )

hist(Study1_df$distance_from_overall_median, main = "Histogram of Distance from Overall Median", xlab = "Distance from Overall Median")

# create a column that is sqrt of distance_from_overall_median

Study1_df <- Study1_df %>%
  mutate(
    sqrt_from_overall_median = sqrt(distance_from_overall_median)
    )

range(Study1_df$sqrt_from_overall_median)

# sum code Major Location for Study 1 & 2
# factor and rename levels 
Study1_df$MajorLocation <- factor(Study1_df$MajorLocation)
levels(Study1_df$MajorLocation) <- c("Arm", "Body", "Hand", "Head", "Neutral")

# set sum coding
contrasts(Study1_df$MajorLocation) <- contr.sum(5)
colnames(contrasts(Study1_df$MajorLocation)) <- levels(Study1_df$MajorLocation)[-5]

# check levels — Neutral should be the reference (dropped) level
contrasts(Study1_df$MajorLocation)

# try as GAM

Study1_df$participant_id <- as.factor(Study1_df$participant_id)
Study1_df$EntryID <- as.factor(Study1_df$EntryID)

# Linear GAM (no smoothing — closest to your lmer, for comparison)
Study1_gam_linear <- bam(
  sqrt_from_overall_median ~ 
    Frequency * NeighborhoodDensity * MajorLocation +
    SessionPromptNumber +
    s(participant_id, bs = "re") +
    s(participant_id, Frequency, bs = "re") +
    s(participant_id, NeighborhoodDensity, bs = "re") +
    s(EntryID, bs = "re"),
  data = Study1_df,
  method = "fREML"
)

plot(fitted(Study1_gam_linear), residuals(Study1_gam_linear))

# Smooth GAM (with three-way interaction)
Study1_gam_smooth <- bam(
  sqrt_from_overall_median ~ 
    MajorLocation +                                          # parametric main effect
    s(Frequency) +                                           # main effect smooth
    s(NeighborhoodDensity) +                                 # main effect smooth
    ti(Frequency, NeighborhoodDensity) +                     # 2-way smooth interaction
    ti(Frequency, by = MajorLocation) +                      # Freq x MajorLocation
    ti(NeighborhoodDensity, by = MajorLocation) +            # ND x MajorLocation
    ti(Frequency, NeighborhoodDensity, by = MajorLocation) + # 3-way interaction
    SessionPromptNumber +
    s(participant_id, bs = "re") +
    s(participant_id, Frequency, bs = "re") +
    s(participant_id, NeighborhoodDensity, bs = "re") +
    s(EntryID, bs = "re"),
  data = Study1_df,
  method = "fREML"
)

plot(fitted(Study1_gam_smooth), residuals(Study1_gam_smooth))
performance::r2(Study1_gam_smooth, type = "conditional")

# compare AIC of Study1_gam_linear and Study1_gam_smooth
AIC(Study1_gam_linear, Study1_gam_smooth)
anova(Study1_gam_linear, Study1_gam_smooth, test = "Chisq")
summary(Study1_gam_smooth)

Study1 <- lmer(
  sqrt_from_overall_median ~ 
    Frequency * NeighborhoodDensity * MajorLocation +
    SessionPromptNumber +
    (1 + Frequency + NeighborhoodDensity || participant_id) +  
    (1 | EntryID),
  data = Study1_df
)

performance::r2(Study1, type = "conditional")

# check random effect variances
VarCorr(Study1)

tab_model(Study1, digits = 3)

# plot effect of frequency with residual datapoints
freq_pred <- ggaverage(Study1, terms = c("Frequency [-2:2 by=0.1]"), ci_level = 0.95, show_data = TRUE, colors = "red", alpha = 0.5)

plot(freq_pred, show_residuals = TRUE, colors = "red", alpha = 0.5) + 
  my_theme() +
  labs(
    title = "Predicted Effect of Frequency on Euclidean Distance from \nOverall Median",
    x = "Frequency",
    y = "Predicted Euclidean Distance from the Median \n(square-root transformed) and Partial Residuals"
  ) +
  theme(panel.border = element_blank(),
        panel.background = element_rect(fill = "white", colour = NA),
        plot.background = element_rect(fill = "white", colour = NA))

Study1_for_plot <- lmer(
    sqrt_from_overall_median ~ 
    NeighborhoodDensity * Frequency * MajorLocation +
    SessionPromptNumber +
    (1 + Frequency + NeighborhoodDensity || participant_id) +  
    (1 | EntryID),
    data = Study1_df
           )

plot_model(Study1_for_plot, type = "int", terms = c("Frequency", "NeighborhoodDensity",
                                           "MajorLocation"),  
           facet.grid = TRUE)

# Extract predicted values from the model
pred_data <- plot_model(Study1_for_plot, 
                        type = "int", 
                        terms = c("Frequency", "NeighborhoodDensity", "MajorLocation"),
                        facet.grid = TRUE)

pred_df <- pred_data[[4]]$data
str(pred_df)
unique(pred_df$group)

range(Study1_df$sqrt_from_overall_median)
range(Study1_df$Frequency)

# get neighborhood density range for arm signs
range(Study1_df$NeighborhoodDensity[Study1_df$MajorLocation == "Arm"])
range(Study1_df$NeighborhoodDensity[Study1_df$MajorLocation == "Body"])
range(Study1_df$NeighborhoodDensity[Study1_df$MajorLocation == "Hand"])

raw_df <- model.frame(Study1_for_plot) %>%
  mutate(facet = as.character(MajorLocation))

ggplot(pred_df, aes(x = x, y = predicted, color = group, fill = group)) +
  geom_point(data = raw_df,
             aes(x = NeighborhoodDensity, y = sqrt_from_overall_median),
             inherit.aes = FALSE,
             colour = "black", alpha = 0.3, size = .5
             ) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = 0.2, color = NA) +
  geom_line() +
  facet_wrap(~ facet) +
  scale_color_manual(values = c("-1.97" = "red", "1.71" = "#2E86C1"), name = "Frequency") +
  scale_fill_manual(values = c("-1.97" = "red", "1.71" = "#2E86C1"), name = "Frequency") +
  labs(
    x = "Neighborhood Density",
    y = "Predicted Distance from Median",
    title = "Predicted values of Euclidean Distance from Overall Median \nby Frequency, Neighborhood Density, and Major Location"
  ) +
  # scale_y_continuous(limits = c(0, 1), expand = c(0, 0)) +
  coord_cartesian(ylim = c(0, 1)) +
  theme_minimal(base_size = 13) +
  theme(
    panel.background = element_rect(fill = "white", color = NA),
    plot.background = element_rect(fill = "white", color = NA),
    panel.grid.major = element_line(color = "grey85", linewidth = 0.3),
    panel.grid.minor = element_blank(),
    strip.background = element_rect(fill = "grey85", color = NA),
    legend.position = "right",
    axis.title = element_text(size = 14),
    axis.text = element_text(size = 14),
    plot.title = element_text(size = 14, face = "bold"),
    legend.title = element_text(size = 14),
     legend.text = element_text(size = 14)
    )


three_names <- c("Frequency:NeighborhoodDensity:MajorLocationArm",
                 "Frequency:NeighborhoodDensity:MajorLocationBody",
                 "Frequency:NeighborhoodDensity:MajorLocationHand",
                 "Frequency:NeighborhoodDensity:MajorLocationHead")

baseline_stats <- function(model, term_names, label) {
  fx       <- fixef(model)
  vc       <- as.matrix(vcov(model))
  beta     <- -sum(fx[term_names])
  se       <- sqrt(sum(vc[term_names, term_names]))
  t_val    <- beta / se
  # use df from a comparable term in lmerTest summary, or approximate:
  df_resid <- nrow(model@frame) - length(fixef(model))
  p_val    <- 2 * pt(-abs(t_val), df = df_resid)
  cat(label, "\n  β =", round(beta, 4), "| SE =", round(se, 4),
      "| t =", round(t_val, 4), "| p =", round(p_val, 4), "\n\n")
}

baseline_stats(Study1, three_names, "Frequency:NeighborhoodDensity:MajorLocationNeutral")

freq_names <- c("Frequency:MajorLocationArm", "Frequency:MajorLocationBody",
                "Frequency:MajorLocationHand", "Frequency:MajorLocationHead")

baseline_stats(Study1, freq_names, "Frequency:MajorLocationNeutral")

Theloc_names <- c("MajorLocationArm", "MajorLocationBody",
               "MajorLocationHand", "MajorLocationHead")


baseline_stats(Study1, loc_names, "MajorLocationNeutral")

# histogram of distance from major location median to check distribution
hist(Study1_df$distance_from_major_location_median, main = "Histogram of Distance from Major Location Median", xlab = "Distance from Major Location Median")

# create a column that is sqrt of distance_from_major_location_median

Study1_df <- Study1_df %>%
  mutate(
    sqrt_from_major_location_median = sqrt(distance_from_major_location_median)
  )

# check if smoothing predictors improves model fit for distance from major location median

Study1_df$participant_id <- as.factor(Study1_df$participant_id)
Study1_df$EntryID <- as.factor(Study1_df$EntryID)

# Linear GAM (no smoothing — closest to your lmer, for comparison)
Study2_gam_linear <- bam(
  sqrt_from_major_location_median ~ 
    Frequency * NeighborhoodDensity * MajorLocation +
    SessionPromptNumber +
    s(participant_id, bs = "re") +
    s(participant_id, Frequency, bs = "re") +
    s(participant_id, NeighborhoodDensity, bs = "re") +
    s(EntryID, bs = "re"),
  data = Study1_df,
  method = "fREML"
)

plot(fitted(Study1_gam_linear), residuals(Study1_gam_linear))

# Smooth GAM (with three-way interaction)
Study2_gam_smooth <- bam(
  sqrt_from_major_location_median ~ 
    MajorLocation +                                          # parametric main effect
    s(Frequency) +                                           # main effect smooth
    s(NeighborhoodDensity) +                                 # main effect smooth
    ti(Frequency, NeighborhoodDensity) +                     # 2-way smooth interaction
    ti(Frequency, by = MajorLocation) +                      # Freq x MajorLocation
    ti(NeighborhoodDensity, by = MajorLocation) +            # ND x MajorLocation
    ti(Frequency, NeighborhoodDensity, by = MajorLocation) + # 3-way interaction
    SessionPromptNumber +
    s(participant_id, bs = "re") +
    s(participant_id, Frequency, bs = "re") +
    s(participant_id, NeighborhoodDensity, bs = "re") +
    s(EntryID, bs = "re"),
  data = Study1_df,
  method = "fREML"
)

plot(fitted(Study1_gam_smooth), residuals(Study1_gam_smooth))
performance::r2(Study2_gam_smooth, type = "conditional")

# compare AIC of Study1_gam_linear and Study1_gam_smooth
AIC(Study2_gam_linear, Study2_gam_smooth)
anova(Study2_gam_linear, Study2_gam_smooth, test = "Chisq")
summary(Study2_gam_smooth)

Study2 <- lmer(
  sqrt_from_major_location_median ~ 
    Frequency * NeighborhoodDensity * MajorLocation +
    SessionPromptNumber +
    (1 + Frequency + NeighborhoodDensity || participant_id) +  
    (1 | EntryID),
  data = Study1_df
)

performance::r2(Study2, type = "conditional")

Study2 <- lmer(
  sqrt_from_major_location_median ~ 
    Frequency * NeighborhoodDensity * MajorLocation +
    SessionPromptNumber +
    (1 + Frequency + NeighborhoodDensity | participant_id) +  
    (1 | EntryID),
  data = Study1_df
)

performance::r2(Study2, type = "conditional")

Study2 <- lmer(
  sqrt_from_major_location_median ~ 
    Frequency * NeighborhoodDensity * MajorLocation +
    SessionPromptNumber +
    (1 + Frequency | participant_id) +  
    (1 | EntryID),
  data = Study1_df
)

performance::r2(Study2, type = "conditional")

Study2 <- lmer(
  sqrt_from_major_location_median ~ 
    Frequency * NeighborhoodDensity * MajorLocation +
    SessionPromptNumber +
    (1 | participant_id) +  
    (1 | EntryID),
  data = Study1_df
)

performance::r2(Study2, type = "conditional")

tab_model(Study2, digits = 3, p.style = "stars", p.threshold = 0.0125)

baseline_stats(Study2, three_names, "Frequency:NeighborhoodDensity:MajorLocationNeutral")
baseline_stats(Study2, freq_names, "Frequency:MajorLocationNeutral")
baseline_stats(Study2, loc_names, "MajorLocationNeutral")

Study3_df <- medians %>%
  # remove compounds
  filter(MajorLocation != "Compound") %>%
  filter(NumberOfMorphemes == 1)

# rescale Session Prompt Number and neighborhood density for Study 3
Study3_df <- Study3_df %>%

  mutate(
    SessionPromptNumber = (Session.Prompt.Number - mean(Session.Prompt.Number, na.rm = TRUE)) / 
      sd(Session.Prompt.Number, na.rm = TRUE),
    NeighborhoodDensity = (NeighborhoodDensity - mean(NeighborhoodDensity, na.rm = TRUE)) /
      sd(NeighborhoodDensity, na.rm = TRUE)
  )
# check distribution of vertical distance from overall median
hist(Study3_df$y_distance_from_median, main = "Histogram of Vertical Distance from Overall Median", xlab = "Distance from Overall Median")

# sum code Major Location for Study 3 & 4
# factor and rename levels 
Study3_df$MajorLocation <- factor(Study3_df$MajorLocation)
levels(Study3_df$MajorLocation) <- c("Arm", "Body", "Hand", "Head", "Neutral")

# set sum coding
contrasts(Study3_df$MajorLocation) <- contr.sum(5)
colnames(contrasts(Study3_df$MajorLocation)) <- levels(Study3_df$MajorLocation)[-5]

# check levels — Neutral should be the reference (dropped) level
contrasts(Study3_df$MajorLocation)

Study3 <- lmer(
  y_distance_from_median ~ 
    Frequency * NeighborhoodDensity * MajorLocation +
    SessionPromptNumber +
    (1 + Frequency + NeighborhoodDensity || participant_id) + 
    (1 | EntryID),
  data = Study3_df
)

performance::r2(Study3, type = "conditional")

tab_model(Study3, digits = 3, p.style = "stars", p.threshold = 0.0125)

baseline_stats(Study3, three_names, "Frequency:NeighborhoodDensity:MajorLocationNeutral")
baseline_stats(Study3, freq_names, "Frequency:MajorLocationNeutral")
baseline_stats(Study3, loc_names, "MajorLocationNeutral")

# plot predicted frequency effect

# histogram of distance from major location median to check distribution
hist(Study3_df$y_distance_from_major_location_median, main = "Histogram of Distance from Major Location Median", xlab = "Distance from Major Location Median")

# table with counts of unique EntryIDs and ResponseIDs for each major location category
Study3_df %>%
  group_by(MajorLocation) %>%
  summarise(
    n_signs = n_distinct(EntryID),
    n_responses = n_distinct(Response.ID),
    .groups = "drop"
  ) %>%
  arrange(MajorLocation)

Study4 <- lmer(
  y_distance_from_major_location_median ~ 
    Frequency * NeighborhoodDensity * MajorLocation +
    SessionPromptNumber +
    (1 + Frequency + NeighborhoodDensity || participant_id) + 
    (1 | EntryID),
  data = Study3_df
)

performance::r2(Study4, type = "conditional")

plot_model(Study4, type = "int", terms = c("Frequency", "MajorLocation")) 

tab_model(Study4, digits = 3, p.style = "stars", p.threshold = 0.0125)

three_names <- c("Frequency:MajorLocationArm:NeighborhoodDensity",
                 "Frequency:MajorLocationBody:NeighborhoodDensity",
                 "Frequency:MajorLocationHand:NeighborhoodDensity",
                 "Frequency:MajorLocationHead:NeighborhoodDensity")

nd_names <- c("MajorLocationArm:NeighborhoodDensity",
              "MajorLocationBody:NeighborhoodDensity",
              "MajorLocationHand:NeighborhoodDensity",
              "MajorLocationHead:NeighborhoodDensity")


baseline_stats(Study4, three_names, "Frequency:NeighborhoodDensity:MajorLocationNeutral")

baseline_stats(Study4, freq_names, "Frequency:MajorLocationNeutral")

baseline_stats(Study4, loc_names, "MajorLocationNeutral")  

# get estimates from baseline_stats function for each major location category

# print single tab model for all four studies with estimates and p values
tab_model(Study1, Study2, Study3, Study4, digits = 3, 
          p.style = "numeric", 
          show.ci = FALSE, 
          show.p = TRUE)


# plot historgram of unique signs in each major location category according to frequency
head_signs <- Study3_df %>%
  filter(MajorLocation == "Head")

ggplot(head_signs, aes(x = Frequency)) +
  geom_histogram(binwidth = 0.5, fill = "lightblue", color = "black") +
  labs(title = "Histogram of Unique Signs in Head Location Category",
       x = "Frequency (z-transformed)",
       y = "Count") +
  my_theme()

body_signs <- Study3_df %>%
  filter(MajorLocation == "Body")
ggplot(body_signs, aes(x = Frequency)) +
  geom_histogram(binwidth = 0.5, fill = "lightgreen", color
                 = "black")

neutral_signs <- Study3_df %>%
  filter(MajorLocation == "Neutral")
ggplot(neutral_signs, aes(x = Frequency)) +
  geom_histogram(binwidth = 0.5, fill = "lightgray", color = "black")

arm_signs <- Study3_df %>%
  filter(MajorLocation == "Arm")

ggplot(arm_signs, aes(x = Frequency)) +
  geom_histogram(binwidth = 0.5, fill = "lightcoral", color = "black") +
  labs(title = "Histogram of Unique Signs in Arm Location Category",
       x = "Frequency (z-transformed)",
       y = "Count") +
  my_theme()

# compare frequency of major location categories with a kruskal-wallis test
kruskal.test(Frequency ~ MajorLocation, data = Study3_df)

# get mean frequency for each major location category
mean_freq <- Study3_df %>%
  group_by(MajorLocation) %>%
  summarize(mean_freq = mean(Frequency, na.rm = TRUE))

# count unique signs in each category
sign_counts <- Study3_df %>%
  group_by(MajorLocation) %>%
  summarize(unique_signs = n_distinct(EntryID))






