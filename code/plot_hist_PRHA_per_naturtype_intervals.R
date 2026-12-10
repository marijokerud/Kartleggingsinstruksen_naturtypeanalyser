Sys.setlocale("LC_ALL", "Norwegian") #works with æøå or use "no_NB.utf8"


#### ALL DATA POINTS: 4-PANEL HISTOGRAMS WITH DIFFERENT INTERVALS ####

library(dplyr)
library(ggplot2)
library(purrr)
library(stringr)
library(tibble)
library(patchwork)
library(scales)

# ---- method table ----
metode_tabell <- tribble(
  ~metode,              ~`0`, ~`1`, ~`2`, ~`3`, ~`4`,
  "Lik intervall",       0.20, 0.20, 0.20, 0.20, 0.20,
  "Stor-i-midten",       0.05, 0.25, 0.40, 0.25, 0.05,
  "Økende intervall",    0.05, 0.10, 0.15, 0.20, 0.25,
  "Avtakende intervall", 0.25, 0.20, 0.15, 0.10, 0.05
)

# Convert interval proportions to cumulative probabilities
metode_breaks <- metode_tabell %>%
  rowwise() %>%
  mutate(cum_probs = list(cumsum(c_across(`0`:`4`))[1:4])) %>%
  ungroup()


save_hist_plot_panels_labeled_PRHA <- function(data, save_dir = "output/hist_plot_panels_labeled_PRHA") {
  
  dir.create(save_dir, showWarnings = FALSE, recursive = TRUE)
  
  walk(unique(na.omit(data$naturtypekode_extra_short)), function(title) {
    
    df_sub <- data %>%
      filter(
        NiN_variable_code == "PRHA",
        naturtypekode_extra_short == title,
        !is.na(NiN_variable_value)
      )
    
    if (nrow(df_sub) == 0) {
      message("Skipping ", title, " (no PRHA data).")
      return(invisible(NULL))
    }
    
    x_rng <- range(df_sub$NiN_variable_value, na.rm = TRUE)
    
    # Wider plotting range so bars at min/max are not removed
    x_plot_rng <- x_rng + c(-0.5, 0.5)
    
    # Avoid problems if all values are identical
    if (x_rng[1] == x_rng[2]) {
      x_plot_rng <- x_rng + c(-0.5, 0.5)
    }
    
    # Histogram count max for label placement
    hist_info <- hist(
      df_sub$NiN_variable_value,
      breaks = seq(x_plot_rng[1], x_plot_rng[2], by = 1),
      plot = FALSE
    )
    
    y_max <- max(hist_info$counts, na.rm = TRUE)
    y_label <- y_max * 0.95
    
    plot_list <- map(seq_len(nrow(metode_breaks)), function(i) {
      
      metode_name <- metode_breaks$metode[i]
      probs <- unlist(metode_breaks$cum_probs[i])
      
      # Interval boundaries based on quantiles of ALL PRHA data points
      vlines <- as.numeric(
        quantile(
          df_sub$NiN_variable_value,
          probs = probs,
          na.rm = TRUE,
          type = 7
        )
      )
      
      bounds <- c(x_plot_rng[1], vlines, x_plot_rng[2])
      
      # Midpoints for labels 0-4
      label_df <- tibble(
        klasse = factor(0:4),
        x = (bounds[-length(bounds)] + bounds[-1]) / 2,
        y = y_label
      )
      
      axis_breaks <- seq(
        floor(x_rng[1]),
        ceiling(x_rng[2]),
        by = 1
      )
      
      ggplot(df_sub, aes(x = NiN_variable_value)) +
        geom_histogram(
          binwidth = 1,
          boundary = -0.5,
          fill = "skyblue",
          color = "black"
        ) +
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
          breaks = axis_breaks,
          labels = label_number(
            big.mark = " ",
            decimal.mark = ",",
            accuracy = 1
          )
        ) +
        coord_cartesian(xlim = x_plot_rng) +
        labs(
          title = metode_name,
          x = "No. habitat species",
          y = "Count"
        ) +
        theme_minimal() +
        theme(
          plot.title = element_text(size = 16, face = "bold"),
          axis.title.x = element_text(size = 14),
          axis.title.y = element_text(size = 14),
          axis.text.x  = element_text(size = 12, color = "black"),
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
        paste0(
          "hist_panel_",
          str_replace_all(title, "[^[:alnum:]]+", "_"),
          "_PRHA.png"
        )
      ),
      plot = p_panel,
      width = 16,
      height = 12,
      dpi = 300
    )
  })
}


save_hist_plot_panels_labeled_PRHA(data_clean7)




----------------------------------------------------------------
#### RED-LISTED SPECIES: HISTOGRAM PANELS SPLIT BY metode_tabell ####

library(dplyr)
library(ggplot2)
library(purrr)
library(stringr)
library(tibble)
library(patchwork)
library(scales)

# ---- method table ----
metode_tabell <- tribble(
  ~metode,            ~`0`, ~`1`, ~`2`, ~`3`, ~`4`,
  "Lik intervall", 0.20, 0.20, 0.20, 0.20, 0.20,
  "Stor-i-midten", 0.05, 0.25, 0.40, 0.25, 0.05,
  "Økende intervall", 0.05, 0.10, 0.15, 0.20, 0.25,
  "Avtakende intervall", 0.25, 0.20, 0.15, 0.10, 0.05
)

# Convert interval probabilities to cumulative probabilities for vertical lines
metode_breaks <- metode_tabell %>%
  rowwise() %>%
  mutate(cum_probs = list(cumsum(c_across(`0`:`4`))[1:4])) %>%
  ungroup()


# ---- function to save 4-panel histograms for red-listed species ----
save_hist_panels_labeled_PRHA <- function(
    data,
    save_dir = "hist_plot_panels_labeled_PRHA"
) {
  dir.create(save_dir, showWarnings = FALSE, recursive = TRUE)
  
  data <- data %>%
    mutate(
      NiN_variable_code_short = substr(NiN_variable_code, 1, 4),
      redlist_species = substr(NiN_variable_code, 6, 7)
    ) %>%
    filter(
      NiN_variable_code_short == "PRHA",
      !is.na(NiN_variable_value),
      !is.na(naturtypekode_extra_short),
      !is.na(redlist_species)
    )
  
  walk(unique(data$naturtypekode_extra_short), function(title) {
    
    redlist_groups <- data %>%
      filter(naturtypekode_extra_short == title) %>%
      distinct(redlist_species) %>%
      pull(redlist_species)
    
    walk(redlist_groups, function(species_code) {
      
      df_sub <- data %>%
        filter(
          naturtypekode_extra_short == title,
          redlist_species == species_code
        )
      
      if (nrow(df_sub) == 0) {
        message("Skipping ", title, " / ", species_code, " (no data).")
        return(invisible(NULL))
      }
      
      x_rng <- range(df_sub$NiN_variable_value, na.rm = TRUE)
      
      # Avoid problems if all values are identical
      if (x_rng[1] == x_rng[2]) {
        x_rng <- x_rng + c(-0.1, 0.1)
      }
      
      # Get histogram count max once so label placement is stable
      hist_info <- hist(df_sub$NiN_variable_value, breaks = 20, plot = FALSE)
      y_max <- max(hist_info$counts, na.rm = TRUE)
      y_label <- y_max * 0.95
      
      plot_list <- map(seq_len(nrow(metode_breaks)), function(i) {
        
        metode_name <- metode_breaks$metode[i]
        probs <- unlist(metode_breaks$cum_probs[i])
        
        # Quantile positions for vertical lines
        vlines <- round(
          as.numeric(
            quantile(
              df_sub$NiN_variable_value,
              probs = probs,
              na.rm = TRUE,
              type = 7
            )
          ),
          1
        )
        
        bounds <- c(x_rng[1], vlines, x_rng[2])
        
        # Midpoints for labels 0-4
        label_df <- tibble(
          klasse = factor(0:4),
          x = (bounds[-length(bounds)] + bounds[-1]) / 2,
          y = y_label
        )
        
        # Regular pretty axis ticks + vertical line values
        axis_breaks <- sort(unique(c(
          scales::breaks_pretty(n = 6)(x_rng),
          vlines
        )))
        
        ggplot(df_sub, aes(x = NiN_variable_value)) +
          geom_histogram(
            bins = 20,
            fill = "skyblue",
            color = "black"
          ) +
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
            labels = label_number(
              big.mark = " ",
              decimal.mark = ",",
              accuracy = 1
            )
          ) +
          labs(
            title = metode_name,
            x = "No. PRHA species",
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
      
      naturtype_text <- df_sub %>%
        distinct(naturtype) %>%
        pull(naturtype) %>%
        na.omit() %>%
        paste(collapse = ", ")
      
      plot_title <- paste0(
        title,
        " - ",
        naturtype_text
      )
      
      p_panel <- wrap_plots(plotlist = plot_list, ncol = 2) +
        plot_annotation(title = plot_title)
      
      ggsave(
        filename = file.path(
          save_dir,
          paste0(
            "hist_panel_",
            str_replace_all(title, "[^[:alnum:]]+", "_"),
            str_replace_all(species_code, "[^[:alnum:]]+", "_"),
            "_PRHA.png"
          )
        ),
        plot = p_panel,
        width = 16,
        height = 12,
        dpi = 300
      )
    })
  })
}


save_hist_panels_labeled_PRHA(data_clean7)
