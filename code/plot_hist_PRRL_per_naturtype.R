Sys.setlocale("LC_ALL", "Norwegian") # works with æøå or use "no_NB.utf8"

library(dplyr)
library(ggplot2)
library(purrr)
library(stringr)
library(tibble)
library(patchwork)
library(scales)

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


# ------------------------------------------------------------
# One separate figure per redlist_category
# ------------------------------------------------------------
save_hist_plot_panels_labeled_PRRL <- function(
    data,
    group_var = "naturtypekode_extra_short",
    save_dir = "hist_plot_panels_labeled_PRRL"
) {
  dir.create(save_dir, showWarnings = FALSE, recursive = TRUE)
  
  data_prrl <- data %>%
    mutate(
      NiN_variable_code_short = substr(NiN_variable_code, 1, 4),
      redlist_category = substr(NiN_variable_code, 6, 7)
    ) %>%
    filter(
      NiN_variable_code_short == "PRRL",
      !is.na(NiN_variable_value),
      !is.na(.data[[group_var]]),
      !is.na(redlist_category)
    )
  
  walk(sort(unique(na.omit(data_prrl[[group_var]]))), function(title) {
    
    df_title <- data_prrl %>%
      filter(.data[[group_var]] == title)
    
    category_levels <- sort(unique(na.omit(df_title$redlist_category)))
    
    walk(category_levels, function(category_code) {
      
      df_sub <- df_title %>%
        filter(redlist_category == category_code)
      
      if (nrow(df_sub) == 0) {
        message("Skipping ", title, " / ", category_code, " (no data).")
        return(invisible(NULL))
      }
      
      x_rng <- range(df_sub$NiN_variable_value, na.rm = TRUE)
      
      # Expand x-range so lowest/highest bars are not clipped
      x_plot_rng <- c(
        floor(x_rng[1]) - 0.5,
        ceiling(x_rng[2]) + 0.5
      )
      
      if (x_rng[1] == x_rng[2]) {
        x_plot_rng <- c(x_rng[1] - 0.5, x_rng[2] + 0.5)
      }
      
      axis_breaks <- seq(
        floor(x_plot_rng[1] + 0.5),
        ceiling(x_plot_rng[2] - 0.5),
        by = 1
      )
      
      hist_info <- hist(
        df_sub$NiN_variable_value,
        breaks = seq(x_plot_rng[1], x_plot_rng[2], by = 1),
        plot = FALSE
      )
      
      y_max <- max(hist_info$counts, na.rm = TRUE)
      y_label <- ifelse(is.finite(y_max) && y_max > 0, y_max * 0.95, 1)
      
      plot_list <- map(seq_len(nrow(metode_breaks)), function(i) {
        
        metode_name <- metode_breaks$metode[i]
        probs <- unlist(metode_breaks$cum_probs[i])
        
        vlines <- as.numeric(
          quantile(
            df_sub$NiN_variable_value,
            probs = probs,
            na.rm = TRUE,
            type = 7
          )
        )
        
        bounds <- c(x_plot_rng[1], vlines, x_plot_rng[2])
        
        label_df <- tibble(
          klasse = factor(0:4),
          x = (bounds[-length(bounds)] + bounds[-1]) / 2,
          y = y_label
        )
        
        ggplot(df_sub, aes(x = NiN_variable_value)) +
          geom_histogram(
            binwidth = 1,
            boundary = -0.5,
            fill = "skyblue",
            color = "black"
          ) +
          geom_vline(
            xintercept = unique(vlines),
            linetype = "dashed",
            linewidth = 1,
            color = "red"
          ) +
          geom_text(
            data = label_df,
            aes(x = x, y = y, label = klasse),
            inherit.aes = FALSE,
            size = 5,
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
            x = "No. red-list species",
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
      
      naturtype_text <- if ("naturtype" %in% names(df_sub)) {
        df_sub %>%
          distinct(naturtype) %>%
          pull(naturtype) %>%
          na.omit() %>%
          paste(collapse = ", ")
      } else {
        ""
      }
      
      plot_title <- if (naturtype_text != "") {
        paste0(title, " - ", naturtype_text, " - redlist category: ", category_code)
      } else {
        paste0(title, " - redlist category: ", category_code)
      }
      
      p_panel <- wrap_plots(plotlist = plot_list, ncol = 2) +
        plot_annotation(title = plot_title)
      
      # ---- Save as PNG ----
      ggsave(
        filename = file.path(
          save_dir,
          paste0(
            "hist_panel_",
            str_replace_all(title, "[^[:alnum:]]+", "_"),
            "_redlist_",
            str_replace_all(category_code, "[^[:alnum:]]+", "_"),
            "_PRRL.png"
          )
        ),
        plot = p_panel,
        width = 16,
        height = 12,
        dpi = 300
      )
      # ---- Save as PDF ----
      ggsave(
        filename = file.path(
          save_dir,
          paste0(
            "hist_panel_",
            str_replace_all(title, "[^[:alnum:]]+", "_"),
            "_redlist_",
            str_replace_all(category_code, "[^[:alnum:]]+", "_"),
            "_PRRL.pdf"
          )
        ),
        plot = p_panel,
        width = 16,
        height = 12,
        units = "in",
        device = cairo_pdf
      )
    })
  })
}

save_hist_plot_panels_labeled_PRRL(
  data_clean7,
  group_var = "naturtypekode_extra_short",
  save_dir = "output/hist_plot_panels_labeled_PRRL"
)



----------------------------------------------------------------------------------------------------------------------
#### OLD CODE
#### ALL DATA POINTS ####

save_hist_plots <- function(data, save_dir = "hist_plots_red_list_species") {
  dir.create(save_dir, showWarnings = FALSE, recursive = TRUE)
  
  data <- data %>%
    mutate(NiN_variable_code_short = substr(NiN_variable_code, 1, 4)) %>% 
    mutate(redlist_category = substr(NiN_variable_code, 6, 7))
  
  walk(unique(na.omit(data$naturtypekode_extra_short)), function(title) {
    
    df_sub <- data %>%
      filter(
        NiN_variable_code_short == "PRRL",
        naturtypekode_extra_short == title
      )
    
    if (nrow(df_sub) == 0) {
      message("Skipping ", title, " (no data).")
      return(invisible())
    }
    
    p <- ggplot(df_sub, aes(x = NiN_variable_value)) +
      geom_histogram(bins = 15, fill = "skyblue", color = "black") +
      facet_wrap(~ redlist_category, scales = "free_x") +
      labs(
        title = title,
        x = "No. red-list species",
        y = "Count"
      ) +
      theme_minimal() +
      theme(
        plot.title = element_text(size = 18),
        axis.title.x = element_text(size = 18),
        axis.title.y = element_text(size = 18),
        axis.text.x  = element_text(size = 14, color = "black"),
        axis.text.y  = element_text(size = 14, color = "black"),
        strip.text = element_text(size = 14, face = "bold")
      )
    
    ggsave(
      filename = file.path(
        save_dir,
        paste0("hist_", str_replace_all(title, "[^[:alnum:]]+", "_"), "_PRRL.png")
      ),
      plot = p,
      width = 12,
      height = 8,
      dpi = 300
    )
  })
}


save_hist_plots(data_clean7)

#################### FULL NATURE TYPE DETAIL ####################
save_hist_plots <- function(data, save_dir = "hist_plots__red_list_species") {
  dir.create(save_dir, showWarnings = FALSE, recursive = TRUE)
  
  data <- data %>%
    mutate(NiN_variable_code_short = substr(NiN_variable_code, 1, 4)) %>% 
    mutate(redlist_species = substr(NiN_variable_code, 6, 7))
  
  walk(unique(na.omit(data$naturtypekode_short)), function(title) {
    
    df_sub <- data %>%
      filter(
        NiN_variable_code_short == "PRRL",
        naturtypekode_short == title
      )
    
    if (nrow(df_sub) == 0) {
      message("Skipping ", title, " (no data).")
      return(invisible())
    }
    
    p <- ggplot(df_sub, aes(x = NiN_variable_value)) +
      geom_histogram(bins = 15, fill = "skyblue", color = "black") +
      facet_wrap(~ redlist_species, scales = "free_x") +
      labs(
        title = title,
        x = "No. red-list species",
        y = "Count"
      ) +
      theme_minimal() +
      theme(
        plot.title = element_text(size = 18),
        axis.title.x = element_text(size = 18),
        axis.title.y = element_text(size = 18),
        axis.text.x  = element_text(size = 14, color = "black"),
        axis.text.y  = element_text(size = 14, color = "black"),
        strip.text = element_text(size = 14, face = "bold")
      )
    
    ggsave(
      filename = file.path(
        save_dir,
        paste0("hist_", str_replace_all(title, "[^[:alnum:]]+", "_"), "_PRRL.png")
      ),
      plot = p,
      width = 12,
      height = 8,
      dpi = 300
    )
  })
}


save_hist_plots(data_clean7)
