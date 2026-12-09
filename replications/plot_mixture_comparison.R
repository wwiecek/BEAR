# Reproduce the matched OSC and SCORE comparison for the optimism paper.
library(tidyverse)
library(patchwork)
source("R/helpers.R")
source("R/mix.R")
source("R/psr.R")
source("R/fit_density_calc.R")
source("R/plot_mixture.R")
source("replications/mixture_inputs.R")

set.seed(42)
bear_list_thin <- replication_mixture_inputs()
mixtures <- load_all_mixtures(mixture_dir = "replications/mixtures")
psr_table <- read_csv("replications/power_sign_rep.csv", show_col_types = FALSE) %>%
  transmute(dataset, PoS = assurance)

output_path <- "paper/figures/mixtures_plot_replication_projects.pdf"
text_width_cm <- 16.5
panel_title_size <- 7.2
group_colors <- c(original_result = "#4D4D4D", replication_result = "#B8860B")
replication_labels <- c(
  "SCORE original" = "SCORE original\nsocial & behav. sci.",
  "SCORE_replications" = "SCORE replications\nsocial & behav. sci.",
  "OSC original" = "OpenSciCollab original\npsychology",
  "OSC" = "OpenSciCollab replications\npsychology"
)

replication_panels <- c(
  "SCORE original", "SCORE_replications", "OSC original", "OSC"
)
replication_color_keys <- c(
  "SCORE original" = "original_result",
  "SCORE_replications" = "replication_result",
  "OSC original" = "original_result",
  "OSC" = "replication_result"
)

missing_replication_panels <- setdiff(replication_panels, names(mixtures))
if (length(missing_replication_panels) > 0) {
  stop("Missing replication comparison mixtures for: ",
       paste(missing_replication_panels, collapse = ", "))
}

replication_plotlist <- Map(function(dataset, color_key) {
  dt <- bear_list_thin[[dataset]] %>%
    mutate(group = color_key)
  meanpwr <- psr_table$PoS[psr_table$dataset == dataset]

  plot_mixture_v4(
    mixtures[[dataset]],
    dt,
    nm = replication_labels[dataset],
    color_map = group_colors,
    bin_width = 0.245,
    ymax = 0.7,
    meanpwr = round(meanpwr, 2),
    show_corrected = TRUE,
    show_fitted = FALSE,
    corrected_colour = group_colors[color_key],
    align_corrected_above_threshold = TRUE
  ) +
    theme(plot.title = element_text(size = panel_title_size),
          axis.text = element_text(size = panel_title_size * 0.75))
}, replication_panels, replication_color_keys[replication_panels])

mixtures_plot_replication_projects <- wrap_plots(replication_plotlist,
                                                 ncol = 4) +
  plot_annotation(caption = "|z|") &
  theme(plot.caption = element_text(hjust = 0.5),
        axis.text = element_text(size = panel_title_size * 0.75))

ggsave(output_path, mixtures_plot_replication_projects,
       height = 5 * text_width_cm / 14,
       width = text_width_cm, units = "cm",
       device = cairo_pdf)
