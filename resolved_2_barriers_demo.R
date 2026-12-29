# Portfolio adaptation of the original forest-plot script
# ALL estimates below are fabricated for demonstration, not patient data or study results.
# This script visualizes precomputed odds ratios and confidence intervals; it does not fit a regression model.
# Run from the repository root after installing ggplot2.
library(ggplot2)

#resolved two barrier 


# Create dataframes for each visit month
month_6_2br <- data.frame(
  Outcome = c( "Healthcare Barriers", 
              "Economic Stability Barriers", "Social and Community Context Barriers"),
  OR = c(1.37, 0.87, 1.43),
  Lower = c(0.47, 0.44, 0.53),
  Upper = c(4.03, 1.73, 3.86),
  visit_month = "6 months"
)

month_12_2br <- data.frame(
  Outcome = c( "Healthcare Barriers", 
               "Economic Stability Barriers", "Social and Community Context Barriers"),
  OR = c(2.56, 3.12, 0.97),
  Lower = c(1.21, 1.15, 0.33),
  Upper = c(5.43, 8.47, 2.84),
  visit_month = "12 months"
)

month_24_2br <- data.frame(
  Outcome = c( "Healthcare Barriers", 
               "Economic Stability Barriers", "Social and Community Context Barriers"),
  OR = c(0.63, 2.45, 1.27),
  Lower = c(0.26, 1.20, 0.41),
  Upper = c(1.50, 5.00, 3.89),
  visit_month = "24 months"
)

# Combine all months
two_barrierR <- rbind(month_6_2br, month_12_2br, month_24_2br)

# Set factor levels for consistent ordering
Outcome_order <- c("Education Barriers", "Language Barriers", 
                   "Healthcare Barriers", "Economic Stability Barriers", 
                   "Social and Community Context Barriers")
two_barrierR$Outcome <- factor(two_barrierR$Outcome, levels = Outcome_order)
two_barrierR$visit_month <- factor(two_barrierR$visit_month, levels = c("24 months", "12 months", "6 months"))

# Set color palettes
dotCOLS <- c("24 months" = "#a6d8f0", "12 months" = "#f9b282", "6 months" = "palegreen")
barCOLS <- c("24 months" = "#008fd5", "12 months" = "#de6b35", "6 months" = "seagreen")

# Create forest plot
plot <- ggplot(two_barrierR, aes(y = Outcome, color = visit_month, fill = visit_month)) +
  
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
  ggtitle("Resolved Long COVID - Two Barriers (SYNTHETIC DEMO)") +
  
  theme_minimal() +
  theme(
    text = element_text(size = 15),
    plot.title = element_text(hjust = 0.5, face = "bold"),
    legend.position = "right"  # Show the month key for standalone figures
  )

# Save the plot as a separate file.
dir.create("figures", recursive = TRUE, showWarnings = FALSE)
print(plot)
ggsave("figures/resolved_2_barriers_demo.pdf", plot = plot, width = 10, height = 6.5, units = "in")
