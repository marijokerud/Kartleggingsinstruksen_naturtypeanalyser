# Samlet analyse av lokaliteter med areal under 500, 1000 og 2500 m2
# Forutsetter at datasettet data_clean7 allerede er lastet inn i R.

library(dplyr)
library(openxlsx)

options(scipen = 999)

# Les inn naturtypekoder som skal fjernes
library(readxl)

naturtyper_fjernes <- read_excel(
  "data/minsteareal_500.xlsx",
  sheet = "Sheet1"
) %>%
  pull(naturtypekode_short) %>%
  as.character() %>%
  trimws() %>%
  unique()

# Fjern naturtypene fra datasettet
data_clean7_filtrert <- data_clean7 %>%
  filter(
    !as.character(naturtypekode_short) %in% naturtyper_fjernes
  )


# 1. Velg relevante kolonner og fjern duplikater EN gang.
#    Samme definisjon av unike lokaliteter brukes for alle terskler.
data_unik <- data_clean7_filtrert %>%
  select(identifikasjon_lokalId, kartleggingsar,
         naturtypekode_short, naturtype_full, m2, km2) %>%
  distinct(identifikasjon_lokalId, .keep_all = TRUE)

# 2. Beregn antall, prosent og samlet areal under en gitt grense.
beregn_areal <- function(grense, data = data_unik) {
  data %>%
    group_by(naturtypekode_short, naturtype_full) %>%
    summarise(
      antall_totalt = sum(!is.na(m2)),
      antall_under_grense = sum(m2 < grense, na.rm = TRUE),
      sum_areal_m2 = sum(m2[m2 < grense & !is.na(m2)], na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      prosent_under_grense = if_else(
        antall_totalt > 0,
        round(100 * antall_under_grense / antall_totalt, 1),
        NA_real_
      ),
      sum_areal_km2 = sum_areal_m2 / 1000000,
      arealgrense_m2 = grense
    ) %>%
    select(arealgrense_m2, naturtypekode_short, naturtype_full,
           antall_totalt, antall_under_grense, prosent_under_grense,
           sum_areal_m2, sum_areal_km2) %>%
    arrange(desc(sum_areal_m2))
}

# 3. Kjor analysen for alle tre arealgrenser.
tap_av_areal500 <- beregn_areal(500)
tap_av_areal1000 <- beregn_areal(1000)
tap_av_areal2500 <- beregn_areal(2500)

# Samlet tabell (langt format, en rad per naturtype og grense).
tap_av_areal_samlet <- bind_rows(
  tap_av_areal500,
  tap_av_areal1000,
  tap_av_areal2500
)

# Valgfritt: separate datasett med lokaliteter under hver arealgrense.
data_under_500 <- data_unik %>% filter(!is.na(m2), m2 < 500)
data_under_1000 <- data_unik %>% filter(!is.na(m2), m2 < 1000)
data_under_2500 <- data_unik %>% filter(!is.na(m2), m2 < 2500)

# 4. Se resultatene i R.
print(tap_av_areal_samlet, n = Inf)

# 5. Eksporter alle resultatene til ett Excel-dokument.
openxlsx::write.xlsx(
  list(
    "Samlet oversikt" = tap_av_areal_samlet,
    "Under 500 m2" = tap_av_areal500,
    "Under 1000 m2" = tap_av_areal1000,
    "Under 2500 m2" = tap_av_areal2500,
    "Lokaliteter under 500" = data_under_500,
    "Lokaliteter under 1000" = data_under_1000,
    "Lokaliteter under 2500" = data_under_2500
  ),
  file = "output/tap_av_areal_samlet_redusert.xlsx",
  overwrite = TRUE
)

# Filen lagres i gjeldende arbeidsmappe: getwd()

########  FIGUR
library(dplyr)
library(ggplot2)

figurdata <- tap_av_areal_samlet %>%
  mutate(
    arealgrense_m2 = factor(arealgrense_m2, levels = c(500, 1000, 2500)),
    naturtype = paste(naturtypekode_short, naturtype_full, sep = " - ")
  ) %>%
  group_by(naturtype) %>%
  mutate(max_prosent = max(prosent_under_grense, na.rm = TRUE)) %>%
  ungroup() %>%
  mutate(
    naturtype = reorder(naturtype, max_prosent)
  )

ggplot(figurdata, aes(x = arealgrense_m2, y = naturtype, fill = prosent_under_grense)) +
  geom_tile(color = "white") +
  geom_text(aes(label = round(prosent_under_grense, 1)), size = 3) +
  scale_fill_gradient(low = "lightyellow", high = "darkgreen", name = "Prosent") +
  labs(
    title = "Andel lokaliteter under arealgrense per naturtype",
    x = "Arealgrense (m²)",
    y = "Naturtype"
  ) +
  theme_minimal() +
  theme(
    axis.text.y = element_text(size = 8),
    panel.grid = element_blank(),
    plot.title = element_text(hjust = 0.5)
  )


ggsave("output/prosent_under_grense_heatmap_redusert.png", width = 720, height = 1400, dpi = 96, units = "px")
