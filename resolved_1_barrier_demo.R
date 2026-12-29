# Portfolio adaptation of the original forest-plot script
# ALL estimates below are fabricated for demonstration, not patient data or study results.
# This script visualizes precomputed odds ratios and confidence intervals; it does not fit a regression model.
# Run from the repository root after installing ggplot2.
library(ggplot2)

#resolved one barrier 


# Create dataframes for each visit month
month_6_1br <- data.frame(
  Outcome = c("Education Barriers", "Language Barriers", "Healthcare Barriers", 
              "Economic Stability Barriers", "Social and Community Context Barriers"),
  OR = c(3.00, 1.78, 1.35, 2.99, 1.28),
  Lower = c(2.13, 0.91, 0.86, 1.32, 0.65),
  Upper = c(4.22, 3.49, 2.13, 6.75, 2.51),
  visit_month = "6 months"
)

month_12_1br <- data.frame(
  Outcome = c("Education Barriers", "Healthcare Barriers", 
              "Economic Stability Barriers", "Social and Community Context Barriers"),
  OR = c(3.26, 1.53, 1.95, 2.52),
  Lower = c(1.04, 0.72, 1.15, 1.25),
  Upper = c(10.18, 3.25, 3.30, 5.08),
  visit_month = "12 months"
)

month_24_1br <- data.frame(
  Outcome = c("Education Barriers", "Language Barriers", "Healthcare Barriers", 
              "Economic Stability Barriers", "Social and Community Context Barriers"),
  OR = c(1.34, 1.23, 0.89, 1.90, 1.29),
  Lower = c(0.47, 0.73, 0.67, 0.86, 0.63),
  Upper = c(3.81, 2.06, 1.18, 4.18, 2.65),
  visit_month = "24 months"
)

# Combine all months
one_barrierR <- rbind(month_6_1br, month_12_1br, month_24_1br)

# Set factor levels for consistent ordering
Outcome_order <- c("Education Barriers", "Language Barriers", 
                   "Healthcare Barriers", "Economic Stability Barriers", 
                   "Social and Community Context Barriers")
one_barrierR$Outcome <- factor(one_barrierR$Outcome, levels = Outcome_order)
one_barrierR$visit_month <- factor(one_barrierR$visit_month, levels = c("24 months", "12 months", "6 months"))

# Set color palettes
dotCOLS <- c("24 months" = "#a6d8f0", "12 months" = "#f9b282", "6 months" = "palegreen")
barCOLS <- c("24 months" = "#008fd5", "12 months" = "#de6b35", "6 months" = "seagreen")

# Create forest plot
plot <- ggplot(one_barrierR, aes(y = Outcome, color = visit_month, fill = visit_month)) +
  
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
  ggtitle("Resolved Long COVID - One Barrier (SYNTHETIC DEMO)") +
  
  theme_minimal() +
  theme(
    text = element_text(size = 15),
    plot.title = element_text(hjust = 0.5, face = "bold"),
    legend.position = "right"  # Show the month key for standalone figures
  )

# Save the plot as a separate file.
dir.create("figures", recursive = TRUE, showWarnings = FALSE)
print(plot)
ggsave("figures/resolved_1_barrier_demo.pdf", plot = plot, width = 10, height = 6.5, units = "in")
