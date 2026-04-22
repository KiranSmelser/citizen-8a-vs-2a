# R/descriptive/figures.R
# Generates figures

source(file.path(".", "R", "config.R"))
source(file.path(".", "R", "data_import_functions.R"))
source(file.path(".", "R", "descriptive", "functions", "cleaning_functions.R"))
source(file.path(".", "R", "descriptive", "functions", "plotting_functions.R"))

# Figure 5
# --------

# Data Cleaning and Setup for Figure 5 (combined SCN8A + SCN2A)
df_med_duration_5 <- clean_medication_data(dataset = "both")
present_levels <- get_figure5_medication_levels(df_med_duration_5, top_n = 10)
df_durations <- prepare_medication_durations(
  df_med_duration_5,
  present_levels = present_levels
)

# Generate box plot
p_med_duration <- plot_medication_dataset_comparison(df_durations)

ggsave(
  filename = file.path("output", "figures", "fig_5.jpeg"),
  plot     = p_med_duration,
  width    = 20,
  height   = 14,
  dpi      = 600
)


# Figure 5a

df_med_duration_5a <- clean_medication_data(dataset = "both")
cat_prep <- prepare_medication_category_durations(df_med_duration_5a)
df_plot_cat     <- cat_prep$df_plot_cat

# Generate box plot
p_med_cat <- plot_medication_category_dataset_comparison(df_plot_cat)

ggsave(
  filename = file.path("output", "figures", "fig_5a.jpeg"),
  plot     = p_med_cat,
  width    = 20,
  height   = 14,
  dpi      = 600
)
