# Draws the pictures used in the README from the package's own results.
# Run from the package root: Rscript dev/make_figures.R
# Needs devtools and ggplot2 (not package dependencies).

devtools::load_all(quiet = TRUE)
library(ggplot2)

income <- seq(5, 30, by = 0.5) * 1e5
tax <- rbind(
  data.frame(
    income = income,
    tax = tax_payable(income, tax_regime = "new")$tax_value,
    regime = "New regime"
  ),
  data.frame(
    income = income,
    tax = tax_payable(income, tax_regime = "old")$tax_value,
    regime = "Old regime (no investments)"
  )
)

chart <- ggplot(tax, aes(income / 1e5, tax / 1e5, colour = regime)) +
  geom_line(linewidth = 1.2) +
  scale_colour_manual(values = c("#1E88E5", "#FB8C00")) +
  scale_x_continuous(breaks = seq(5, 30, by = 5)) +
  labs(
    title = "How much tax would you pay? (FY 2026-27)",
    subtitle = "Salaried person below 60, calculated with tax_payable()",
    x = "Yearly income (Rs lakh)",
    y = "Tax (Rs lakh)",
    colour = NULL
  ) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "bottom",
    plot.background = element_rect(fill = "white", colour = NA)
  )

ggsave(
  "man/figures/regime-comparison.png",
  chart,
  width = 8,
  height = 4.5,
  dpi = 150
)
