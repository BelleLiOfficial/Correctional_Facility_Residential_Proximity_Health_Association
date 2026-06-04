# Forest plot: Carceral facility proximity & asthma ED visits
# Revised layout: columns = facility type, rows = model, y = buffer radius
library(data.table)
library(ggplot2)
library(readxl)
library(here)

# ── Load & reshape ────────────────────────────────────────────────────────────
dt_wide <- as.data.table(
  read_xlsx("1-Data-Management/1-Dataset/facility_proximity_asthma_associations.xlsx")
)

# Pivot to long: one row per facility_type × buffer × model
dt_ols <- dt_wide[, .(
  facility_type, buffer = buffer_mi,
  model   = "OLS",
  coef    = ols_coef,
  ci_low  = ols_coef - 1.96 * ols_se,
  ci_high = ols_coef + 1.96 * ols_se
)]
dt_conley <- dt_wide[, .(
  facility_type, buffer = buffer_mi,
  model   = "Conley SEs",
  coef    = conley_coef,
  ci_low  = conley_coef - 1.96 * conley_se,
  ci_high = conley_coef + 1.96 * conley_se
)]
dt_sem <- dt_wide[, .(
  facility_type, buffer = buffer_mi,
  model   = "Spatial Error Model",
  coef    = sem_coef,
  ci_low  = sem_coef - 1.96 * sem_se,
  ci_high = sem_coef + 1.96 * sem_se
)]
dt <- rbindlist(list(dt_ols, dt_conley, dt_sem))

# ── Factor levels ─────────────────────────────────────────────────────────────
dt[, facility_label := fifelse(
  facility_type == "jail", "County Jail", "State Prison"
)]
dt[, facility_label := factor(facility_label,
                              levels = c("County Jail", "State Prison"))]
dt[, model := factor(model,
                     levels = c("OLS", "Conley SEs", "Spatial Error Model"))]
dt[, buffer_label := factor(
  paste0(buffer, " mi"),
  levels = c("0.5 mi", "1 mi", "2 mi")
)]

# ── Colour palette ────────────────────────────────────────────────────────────
model_colours <- c(
  "OLS"                 = "#2471A3",
  "Conley SEs"          = "#117A65",
  "Spatial Error Model" = "#884EA0"
)
model_shapes <- c(
  "OLS"                 = 16,
  "Conley SEs"          = 15,
  "Spatial Error Model" = 17
)

# ── Plot ──────────────────────────────────────────────────────────────────────
ggplot(dt, aes(
  x      = coef,
  y      = buffer_label,
  colour = model,
  shape  = model
)) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "grey50") +
  geom_errorbarh(
    aes(xmin = ci_low, xmax = ci_high),
    height    = 0.25,
    linewidth = 0.75,
    position  = position_dodge(width = 0.6)
  ) +
  geom_point(
    size     = 3.5,
    position = position_dodge(width = 0.6)
  ) +
  # ── Exponentiated coefficient labels above each point ──────────────────────
  geom_text(
    aes(label = coef),
    position = position_dodge(width = 0.6),
    vjust    = -0.9,       # sit just above the point
    hjust    = 0.5,
    size     = 4,
    fontface = "bold",
    show.legend = FALSE
  ) +
  # Facet: rows = model, columns = facility type; strips on left
  facet_grid(
    model ~ facility_label,
    scales = "free_x",
    switch = "y"
  ) +
  scale_colour_manual(values = model_colours, guide = "none") +
  scale_shape_manual(values  = model_shapes,  guide = "none") +
  scale_y_discrete(limits = rev(c("0.5 mi", "1 mi", "2 mi"))) +
  scale_x_continuous(
    breaks = seq(-0.25, 1.5, by = 0.25),
    expand = expansion(mult = c(0.15, 0.15))
  ) +
  labs(
    x       = "Adjusted Rate Ratio (95% CI)",
    y       = "Buffer Radius",
    title   = "Residential Proximity to Carceral Facility and Asthma ED Visit Rates per 10,000 (age-standardized): Covariate-Adjusted"
  ) +
  theme_bw(base_size = 14) +
  theme(
    panel.grid.major.y = element_blank(),
    strip.text.x       = element_text(face = "bold", size = 13),
    strip.text.y.left  = element_text(face = "bold", size = 12, angle = 90),
    plot.caption       = element_text(size = 11, colour = "grey25", hjust = 0),
    plot.title         = element_text(size = 15, face = "bold")
  )

ggsave("3-Figures/forest_plot_poster.png", width = 14, height = 12, dpi = 300, bg = "white")