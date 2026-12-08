# =============================================================================
# St Ives Estate soil study: felled (sites 1-15) vs regenerating (sites 16-30)
# Produces:  Figure 1 (physical properties), Figure 2 (chemical properties),
#            Table 1 (summary statistics + Mann-Whitney U tests)
#
# Code generated with Claude (Anthropic), checked and run by the authors.
#
# Packages (install once):
#   install.packages(c("readxl", "dplyr", "tidyr", "ggplot2", "readr"))
# =============================================================================

library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(readr)

data_file <- "Soil_Lab_data.xlsx"

# ---- Settings you might want to change --------------------------------------
group_names  <- c("Felled", "Regenerating")
group_cols   <- c("Felled" = "#D55E00", "Regenerating" = "#0072B2")  # colour-blind safe
felled_sites <- 1:15

# Which variables go in which figure, and their axis labels (edit freely).
# The order here is the panel order in the figure.
physical_vars <- c(
  penetration  = "Penetration resistance (N)",
  infiltration = "Infiltration rate (ml min⁻¹)",
  vwc          = "Volumetric water content (%)",
  grav_moist   = "Gravimetric moisture (%)",
  temperature  = "Temperature (°C)"
)
chemical_vars <- c(
  ph  = "pH (H₂O)",
  om  = "Organic matter, LOI (%)",
  nh4 = "NH₄⁺-N in extract (mg L⁻¹)",
  no3 = "NO₃⁻-N in extract (mg L⁻¹)"
)

# ---- 1. Read each sheet and tidy it to one row per site ----------------------

# Moisture & organic matter (loss on ignition).
# NOTE: the spreadsheet divides by (crucible + soil). The crucible weight has
# to be subtracted first, so these are recalculated here from the raw weights.
mo <- read_excel(data_file, sheet = "Soil Moisture and OM")
names(mo)[1:6] <- c("site", "crucible_id", "crucible", "wet", "dry", "ignited")
mo <- mo |>
  transmute(
    site       = as.integer(site),
    grav_moist = (wet - dry) / (wet - crucible) * 100,   # % of fresh soil mass
    om         = (dry - ignited) / (dry - crucible) * 100 # % of oven-dry soil mass
  )

ph <- read_excel(data_file, sheet = "Soil pH") |>
  select(site = 1, ph = 2) |>
  filter(!is.na(site)) |>
  mutate(site = as.integer(site))

pen <- read_excel(data_file, sheet = "Penatrometer Data") |>
  select(site = 1, penetration = 2) |>
  filter(!is.na(site)) |>
  mutate(site = as.integer(site))

wc <- read_excel(data_file, sheet = "water content ") |>
  select(site = 1, vwc = 2, temperature = 3, elevation = 4) |>
  filter(!is.na(site)) |>
  mutate(site = as.integer(site))

# Infiltration: rate = negative slope of water volume vs time, in ml per minute
# (same method as the spreadsheet's SLOPE formula).
inf_raw <- read_excel(data_file, sheet = "soil infiltration", col_names = FALSE)
time_s  <- suppressWarnings(as.numeric(inf_raw[[1]]))
rows    <- which(!is.na(time_s))
inf <- tibble(
  site = 1:30,
  infiltration = sapply(3:32, function(j) {
    vol <- as.numeric(inf_raw[[j]][rows])
    -coef(lm(vol ~ time_s[rows]))[2] * 60
  })
)

# Nutrients: keep only the sample rows (GP10_1 ... GP10_30); drop washes,
# blanks, drift checks and lab repeats ("27r" etc).
nut <- read_excel(data_file, sheet = "Soil Nutrients ", col_names = FALSE, skip = 2)
nut <- nut |>
  select(id = 1, nh4 = 2, no3 = 5) |>
  filter(grepl("^GP10_\\d+$", id)) |>
  transmute(site = as.integer(sub("GP10_", "", id)),
            nh4 = as.numeric(nh4), no3 = as.numeric(no3))

soil <- list(pen, inf, wc, mo, ph, nut) |>
  Reduce(function(a, b) full_join(a, b, by = "site"), x = _) |>
  mutate(woodland = factor(ifelse(site %in% felled_sites, group_names[1], group_names[2]),
                           levels = group_names)) |>
  arrange(site)

write_excel_csv(soil, "soil_data_combined.csv")

# ---- 2. Statistics: Mann-Whitney U per variable ------------

all_vars <- c(physical_vars, chemical_vars)

long <- soil |>
  pivot_longer(all_of(names(all_vars)), names_to = "variable", values_to = "value") |>
  filter(!is.na(value))

fmt_med <- function(x) sprintf("%.2f (%.2f–%.2f)", median(x),
                               quantile(x, 0.25), quantile(x, 0.75))

stats <- long |>
  group_by(variable) |>
  summarise(
    n_felled   = sum(woodland == "Felled"),
    n_regen    = sum(woodland == "Regenerating"),
    felled     = fmt_med(value[woodland == "Felled"]),
    regen      = fmt_med(value[woodland == "Regenerating"]),
    U          = unname(wilcox.test(value ~ woodland, exact = FALSE)$statistic),
    p          = wilcox.test(value ~ woodland, exact = FALSE)$p.value,
    .groups = "drop"
  ) |>
  mutate(
    Z     = qnorm(p / 2, lower.tail = FALSE),
    r     = Z / sqrt(n_felled + n_regen),        # effect size: 0.1 small, 0.3 medium, 0.5 large
    sig   = case_when(p < 0.001 ~ "***", p < 0.01 ~ "**",
                      p < 0.05 ~ "*", TRUE ~ "ns"),
    label = all_vars[variable]
  )

table1 <- stats |>
  mutate(variable = factor(variable, levels = names(all_vars))) |>
  arrange(variable) |>
  transmute(
    Property                         = label,
    `Felled median (IQR)`            = felled,
    `Regenerating median (IQR)`      = regen,
    U                                = round(U, 1),
    p                                = signif(p, 3),
    r                                = round(r, 2),
    Significance                     = sig
  )
write_excel_csv(table1, "table1_soil_statistics.csv")  # opens cleanly in Excel
print(table1, width = Inf)

# ---- 3. Figures --------------------------------------------------------------

p_text <- function(p) ifelse(p < 0.001, "p < 0.001", sprintf("p = %.3f", p))

make_figure <- function(vars, file, ncol) {
  strip_lab <- setNames(
    paste0(vars, "\n", p_text(stats$p[match(names(vars), stats$variable)]),
           " ", stats$sig[match(names(vars), stats$variable)]),
    names(vars))

  d <- long |>
    filter(variable %in% names(vars)) |>
    mutate(variable = factor(variable, levels = names(vars)))

  g <- ggplot(d, aes(woodland, value, fill = woodland)) +
    geom_boxplot(width = 0.55, alpha = 0.35, outlier.shape = NA,
                 colour = "grey25", linewidth = 0.4) +
    geom_jitter(aes(colour = woodland), width = 0.12, height = 0,
                size = 1.8, alpha = 0.85) +
    facet_wrap(~variable, scales = "free_y", ncol = ncol,
               labeller = as_labeller(strip_lab)) +
    scale_fill_manual(values = group_cols) +
    scale_colour_manual(values = group_cols) +
    labs(x = NULL, y = NULL) +
    theme_classic(base_size = 11) +
    theme(legend.position = "none",
          strip.background = element_blank(),
          strip.text = element_text(face = "bold", size = 9.5),
          panel.grid.major.y = element_line(colour = "grey92", linewidth = 0.3),
          axis.text.x = element_text(colour = "grey15"))

  rows <- ceiling(length(vars) / ncol)
  ggsave(file, g, width = 2.6 * ncol, height = 2.9 * rows, dpi = 300)
  g
}

fig1 <- make_figure(physical_vars, "Figure1_physical_properties.png", ncol = 3)
fig2 <- make_figure(chemical_vars, "Figure2_chemical_properties.png", ncol = 2)
