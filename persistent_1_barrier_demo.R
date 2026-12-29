# Portfolio adaptation of the original forest-plot script
# ALL estimates below are fabricated for demonstration, not patient data or study results.
# This script visualizes precomputed odds ratios and confidence intervals; it does not fit a regression model.
# Run from the repository root after installing ggplot2.
library(ggplot2)

#PERSISTENT #PERSISTENT #PERSISTENT one barrier 
# Create dataframes for each visit month
month_6_1bp <- data.frame(
  Outcome = c("Education Barriers", "Language Barriers", "Healthcare Barriers", 
              "Economic Stability Barriers", "Social and Community Context Barriers"),
  OR = c(0.66, 1.43, 0.64, 1.71, 2.44),
  Lower = c(0.33, 0.51, 0.41, 0.81, 1.16),
  Upper = c(1.33, 3.98, 1.00, 3.62, 5.13),
  visit_month = "6 months"
)

month_12_1bp <- data.frame(
  Outcome = c("Education Barriers", "Language Barriers", "Healthcare Barriers", 
              "Economic Stability Barriers", "Social and Community Context Barriers"),
  OR = c(2.20, 2.29, 0.84, 0.65, 1.27),
  Lower = c(0.86, 1.05, 0.38, 0.24, 0.48),
  Upper = c(5.64, 4.98, 1.87, 1.74, 3.39),
  visit_month = "12 months"
)

month_24_1bp <- data.frame(
  Outcome = c("Education Barriers", "Language Barriers", "Healthcare Barriers", 
              "Economic Stability Barriers", "Social and Community Context Barriers"),
  OR = c(2.01, 0.79, 3.60, 2.55, 1.44),
  Lower = c(0.85, 0.49, 1.21, 0.81, 1.05),
  Upper = c(4.76, 1.27, 10.67, 8.05, 1.98),
  visit_month = "24 months"
)

# Combine all months
one_barrierP <- rbind(month_6_1bp, month_12_1bp, month_24_1bp)

# Set factor levels for consistent ordering
Outcome_order <- c("Education Barriers", "Language Barriers", 
                   "Healthcare Barriers", "Economic Stability Barriers", 
                   "Social and Community Context Barriers")
one_barrierP$Outcome <- factor(one_barrierP$Outcome, levels = Outcome_order)
one_barrierP$visit_month <- factor(one_barrierP$visit_month, levels = c("24 months", "12 months", "6 months"))

# Set color palettes
dotCOLS <- c("24 months" = "#a6d8f0", "12 months" = "#f9b282", "6 months" = "palegreen")
barCOLS <- c("24 months" = "#008fd5", "12 months" = "#de6b35", "6 months" = "seagreen")

# Create forest plot
plot <- ggplot(one_barrierP, aes(y = Outcome, color = visit_month, fill = visit_month)) +
  
  # Reference line at OR = 1
  geom_vline(xintercept = 1, linetype = "dashed", color = "black") +
  
  # Error bars (CI lines)
  geom_errorbarh(
    aes(x = OR, xmin = Lower, xmax = Upper), 
    height = 0.25, 
    position = position_dodge(width = 0.6), 
    linewidth = 1 
  ) +
  
  # Points
  geom_point(
    aes(x = OR), 
    size = 2.5, shape = 21, stroke = 0.5, 
    color = "white", 
    position = position_dodge(width = 0.6)
  ) +
  
  # Color & fill
  scale_fill_manual(values = barCOLS, name = "Visit Months") +
  scale_color_manual(values = dotCOLS, name = "Visit Months") +
  
  # Axis labels
  scale_x_continuous(name = "Odds ratio", n.breaks = 6) +
  ylab("SDOH Domain Barriers") +
  labs(subtitle = "Illustrative estimates only; not actual RECOVER study data") +
  ggtitle("Persistent Long COVID - One Barrier (SYNTHETIC DEMO)") +
  
  theme_minimal() +
  theme(
    text = element_text(size = 15),
    plot.title = element_text(hjust = 0.5, face = "bold"),
    legend.position = "right"  # Show the month key for standalone figures
  )

# Save the plot as a separate file.
dir.create("figures", recursive = TRUE, showWarnings = FALSE)
print(plot)
ggsave("figures/persistent_1_barrier_demo.pdf", plot = plot, width = 10, height = 6.5, units = "in")
