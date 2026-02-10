# install.packages(c("ggplot2","dplyr"))

library(readxl)

beliefs <- read_excel("2025_dr-campaign-beliefs-ci-vietnam_v2.xlsx")
beliefs <- janitor::clean_names(beliefs)

## Factors
beliefs$group <- factor(beliefs$group, levels = c("Control","Treatment"))
beliefs$time <- factor(beliefs$time, levels = c("Pre (2022)", "Post (2025)"))
beliefs$belief <- factor(beliefs$belief, levels = c("Farmed bear bile/gallbladder has medicinal value", "Wild bear bile/gallbladder has medicinal value", 
                                                    "It is very easy to find where to buy wild bear bile / wild bear gall bladder", 
                                                    "It is very easy to find a place to buy farmed bear bile / farmed bear gall bladder",
                                                    "Bear bile is a gift of respect",
                                                    "Bear bile is a gift that shows care",
                                                    "Bears are easy to find in the wild",
                                                    "Using bear bile does not harm bears in the wild"))
# Before creating your plot, reorder the factor

# 2. Make a wide version for the dumbbell segments
segments_beliefs <- beliefs %>%
  select(belief, group, time, estimate) %>%
  pivot_wider(names_from = time, values_from = estimate) %>%
  # Ensure columns exist in the right order
  select(belief, group, `Pre (2022)`, `Post (2025)`)

clean_theme <- theme_minimal(base_size = 13) +
  theme(
    strip.text = element_text(size = 14, face = "bold"),
    axis.title.y = element_blank(),
    axis.title.x = element_text(size = 13),
    axis.text.y = element_text(size = 12, face = "bold"),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    
    # spacing between facets
    panel.spacing = unit(1, "lines"),
    
    # more white space
    plot.margin = margin(10, 20, 10, 20)
  )

likert_labels <- c(
  "1" = "Strongly disagree",
  "2" = "Disagree",
  "3" = "Neither agree nor disagree",
  "4" = "Agree",
  "5" = "Strongly agree"
)

# ----- plot -----
ggplot() +
  
  # Dumbbell segment
  geom_segment(
    data = segments_beliefs,
    aes(
      y = group,
      x = `Pre (2022)`,   # Make sure this is truly the Pre value
      xend = `Post (2025)`
    ),
    size = 1.5,
    color = "white"
  ) +
  
  # Confidence intervals
  geom_errorbarh(
    data = beliefs,
    aes(y = group, xmin = lower_ci, xmax = upper_ci, color = group),
    height = 0.18,
    size = 1
  ) +
  
  # Points for estimates
  geom_point(
    data = beliefs,
    aes(x = estimate, y = group, color = group, shape = time),
    size = 3.8,
    fill = "white",
    stroke = 1
  ) +
  
  # Colors & shapes
  scale_color_manual(
    values = c("Control" = "darkorange", "Treatment" = "darkgreen"),
    name = "Group"
  ) +
  scale_shape_manual(
    values = c("Pre (2022)" = 24, "Post (2025)" = 21),
    name = "Time",
    breaks = c("Post (2025)", "Pre (2022)")
  ) +
  scale_x_continuous(
    name = "Level of Agreement", # New axis title
    breaks = 1:5,                # Explicitly set the breaks at 1, 2, 3, 4, 5
    labels = likert_labels,
    limits = c(1, 5)# Apply the descriptive labels
  ) +
  
  facet_wrap(~ belief, ncol = 1, scales = "free_y") +
  labs(
    x = "Estimated Value",
    title = "Change in Beliefs (Pre → Post) by Group",
    subtitle = "Showing confidence intervals and movement from Pre (circle) to Post (triangle)"
  ) +
  clean_theme
