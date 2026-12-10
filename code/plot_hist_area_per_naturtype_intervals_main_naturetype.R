Sys.setlocale("LC_ALL", "Norwegian") #works with æøå or use "no_NB.utf8"


library(dplyr)
library(purrr)
library(ggplot2)
library(stringr)
library(tidyr)
library(scales)
library(patchwork)
library(tibble)

data_unik_area <- data_clean7 %>%
  select(identifikasjon_lokalId, kartleggingsar,
         naturtypekode_short, naturtypekode_extra_short, naturtype, naturtype_full, m2, km2) %>%
  distinct(identifikasjon_lokalId, .keep_all = TRUE)

#### ALL DATA POINTS ####
#naturtypekode_extra_short

# ---- method table ----
metode_tabell <- tribble(
  ~metode,            ~`0`, ~`1`, ~`2`, ~`3`, ~`4`,
  "Lik intervall", 0.20, 0.20, 0.20, 0.20, 0.20,
  "Stor-i-midten", 0.10, 0.20, 0.40, 0.20, 0.10,
  "Økende intervall", 0.10, 0.15, 0.20, 0.25, 0.30,
  "Avtakende intervall", 0.30, 0.25, 0.20, 0.15, 0.10
)

# Convert interval probabilities to cumulative probs for vertical lines
metode_breaks <- metode_tabell %>%
  rowwise() %>%
  mutate(cum_probs = list(cumsum(c_across(`0`:`4`))[1:4])) %>%
  ungroup()

# ---- function to save 4-panel histograms with interval labels ----
save_hist_panels_labeled_main <- function(data, save_dir = "output/hist_plot_panels_labeled_clean_main_naturetype") {
  dir.create(save_dir, showWarnings = FALSE, recursive = TRUE)
  
  walk(unique(na.omit(data$naturtypekode_extra_short)), function(title) {
    
    df_sub <- data %>%
      filter(naturtypekode_extra_short == title, !is.na(m2))
    
    if (nrow(df_sub) == 0) {
      message("Skipping ", title, " (no data).")
      return(invisible())
    }
    
    # ---- remove outliers ----
    q1 <- quantile(df_sub$m2, 0, na.rm = TRUE)   # as in your code
    q3 <- quantile(df_sub$m2, 0.9, na.rm = TRUE)
    iqr <- q3 - q1
    
    lower <- q1 - 1.5 * iqr
    upper <- q3 + 1.5 * iqr
    
    df_sub <- df_sub %>%
      filter(m2 >= lower, m2 <= upper)
    
    if (nrow(df_sub) == 0) {
      message("Skipping ", title, " (all data removed as outliers).")
      return(invisible())
    }
    
    x_rng <- range(df_sub$m2, na.rm = TRUE)
    
    # Get histogram count max once so label placement is stable
    hist_info <- hist(df_sub$m2, breaks = 20, plot = FALSE)
    y_max <- max(hist_info$counts, na.rm = TRUE)
    y_label <- y_max * 0.95
    
    plot_list <- map(seq_len(nrow(metode_breaks)), function(i) {
      metode_name <- metode_breaks$metode[i]
      probs <- unlist(metode_breaks$cum_probs[i])
      
      # Quantile positions for vertical lines
      vlines <- round(
        as.numeric(quantile(df_sub$m2, probs = probs, na.rm = TRUE, type = 7)),
        1
      )
      
      bounds <- c(x_rng[1], vlines, x_rng[2])
      
      # Midpoints for labels 0-4
      label_df <- tibble(
        klasse = factor(0:4),
        x = (bounds[-length(bounds)] + bounds[-1]) / 2,
        y = y_label
      )
      
      # regular pretty axis ticks + vertical line values
      axis_breaks <- sort(unique(c(
        scales::breaks_pretty(n = 6)(x_rng),
        vlines
      )))
      
      ggplot(df_sub, aes(x = m2)) +
        geom_histogram(bins = 20, fill = "skyblue", color = "black") +
        geom_vline(
          xintercept = vlines,
          linetype = "dashed",
          linewidth = 1,
          color = "red"
        ) +
        geom_text(
          data = label_df,
          aes(x = x, y = y, label = klasse),
          inherit.aes = FALSE,
          size = 6,
          fontface = "bold"
        ) +
        scale_x_continuous(
          limits = x_rng,
          breaks = axis_breaks,
          labels = label_number(big.mark = " ", decimal.mark = ",", accuracy = 1)
        ) +
        labs(
          title = metode_name,
          x = "Areal size m2",
          y = "Count"
        ) +
        theme_minimal() +
        theme(
          plot.title = element_text(size = 16, face = "bold"),
          axis.title.x = element_text(size = 14),
          axis.title.y = element_text(size = 14),
          axis.text.x  = element_text(size = 12, color = "black", angle = 45, hjust = 1),
          axis.text.y  = element_text(size = 12, color = "black")
        )
    })
    
    df_sub <- data %>%
      filter(naturtypekode_extra_short == title) %>%
      filter(!is.na(m2))
    
    if (nrow(df_sub) == 0) {
      message("Skipping ", title, " (no data).")
      return(invisible())
    }
    
    naturtype_text <- df_sub %>%
      distinct(naturtype) %>%
      pull(naturtype) %>%
      na.omit() %>%
      paste(collapse = ", ")
    
    plot_title <- paste(title, "-", naturtype_text)
    
    p_panel <- wrap_plots(plotlist = plot_list, ncol = 2) +
      plot_annotation(title = plot_title)
    
    ggsave(
      filename = file.path(
        save_dir,
        paste0("hist_panel_", str_replace_all(title, "[^[:alnum:]]+", "_"), ".png")
      ),
      plot = p_panel,
      width = 16,
      height = 12,
      dpi = 300
    )
  })
}

# ---- run ----
save_hist_panels_labeled_main(data_unik_area)
