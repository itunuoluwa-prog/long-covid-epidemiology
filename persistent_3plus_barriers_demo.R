# Portfolio adaptation of the original forest-plot script
# ALL estimates below are fabricated for demonstration, not patient data or study results.
# This script visualizes precomputed odds ratios and confidence intervals; it does not fit a regression model.
# Run from the repository root after installing ggplot2.
library(ggplot2)

#persistent three barrier 
# Create dataframes for each visit month
month_6_3bp <- data.frame(
  Outcome = c( 
               "Economic Stability Barriers", "Social and Community Context Barriers"),
  OR = c(1.37, 0.87),
  Lower = c(0.47, 0.46),
  Upper = c(4.01, 1.63),
  visit_month = "6 months"
)

month_12_3bp <- data.frame(
  Outcome = c( 
    "Economic Stability Barriers", "Social and Community Context Barriers"),
  OR = c(3.24, 1.45),
  Lower = c(1.64, 1.10),
  Upper = c(6.40, 1.90),
  visit_month = "12 months"
)

month_24_3bp <- data.frame(
  Outcome = c( 
    "Economic Stability Barriers", "Social and Community Context Barriers"),
  OR = c(0.81, 0.57),
  Lower = c(0.56, 0.24),
  Upper = c(1.17, 1.38),
  visit_month = "24 months"
)

# Combine all months
three_barrierP <- rbind(month_6_3bp, month_12_3bp, month_24_3bp)

# Set factor levels for consistent ordering
Outcome_order <- c("Education Barriers", "Language Barriers", 
                   "Healthcare Barriers", "Economic Stability Barriers", 
                   "Social and Community Context Barriers")
three_barrierP$Outcome <- factor(three_barrierP$Outcome, levels = Outcome_order)
three_barrierP$visit_month <- factor(three_barrierP$visit_month, levels = c("24 months", "12 months", "6 months"))

# Set color palettes
dotCOLS <- c("24 months" = "#a6d8f0", "12 months" = "#f9b282", "6 months" = "palegreen")
barCOLS <- c("24 months" = "#008fd5", "12 months" = "#de6b35", "6 months" = "seagreen")

# Create forest plot
plot <- ggplot(three_barrierP, aes(y = Outcome, color = visit_month, fill = visit_month)) +
  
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
  
  scale_x_continuous(name = "Odds ratio", n.breaks = 6) +
  ylab("SDOH Domain Barriers") +
  labs(subtitle = "Illustrative estimates only; not actual RECOVER study data") +
  ggtitle("Persistent Long COVID - Three Barriers + (SYNTHETIC DEMO)") +
  

  theme_minimal() +
  theme(
    text = element_text(size = 15),
    plot.title = element_text(hjust = 0.5, face = "bold"),
    legend.position = "right"  # Show the month key for standalone figures
  )

# Save the plot as a separate file.
dir.create("figures", recursive = TRUE, showWarnings = FALSE)
print(plot)
ggsave("figures/persistent_3plus_barriers_demo.pdf", plot = plot, width = 10, height = 6.5, units = "in")
