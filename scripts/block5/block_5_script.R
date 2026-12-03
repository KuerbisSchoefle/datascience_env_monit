# Pre-script assignement block 5
### Part A

# Research question:
# 1. Greenness and produkctivity: Does EVI follow GPP through the seasons? WHich tower fits best and when does the relationship break?
# 1.1 Does does nitrogen availability partially explain the break in the relationship between EVI and GPP?

# Hypothesis:
# 1. EVI/ NDVI positively correlate with GPP through the seasons
# 2. nitrogen availability increases GPP, but only explains a small amount of the break in the GPP and EVi as water availability and soil moisture might be more influencing factors

# A.2 data sets
# 1. MODIS MOD13Q1 (250 m, 16 days) for NDVI
# 2. SoilGrids 2.0 (250 m) for nitrogen availability
# 3. my towers: AU-Lit, SE-Svb, US-Bi2 as China and Costa Rica don't have GPP values

#--------------------------------------------------------------------
# Keep a short log while you work, for Part E:

  ## the date you downloaded each dataset,
  ## the settings you used (years, variables, window or radius),
  ## anything that failed and what you did about it

# NDVI data: 250 m pixels, one composite every 16 days, from February 2000, NDVI calculated with script
#   NDVI = (NIR − Red) / (NIR + Red)
#   EVI  = 2.5 · (NIR − Red) / (NIR + 6·Red − 7.5·Blue + 1)

# The script keeps 0 and 1, scales by 0.0001, computes NDVI and EVI per pixel (= 2 x 2 km) and averages that window
# EVI: Blue corrects for haze; less starurated over dense forest than  NDVI, Use reflectance 0-1

# SoilGrids 2.0 (ISRIC): machine-learning maps of soil properties at 250 m,
# six depths from 0–5 cm to 100–200 cm, with uncertainty.

# # The maps store integers ("mapped units"); divide by d_factor for conventional units:
#   nitrogen: cg/kg -> /100 -> g/kg 

#--------------------------------------------------------------------------
### Part C: Prepare and merge the data 

# 1. Flux data. Use the FLUXNET daily files (FLUXMET_DD) or aggregate your half-hourly data from Block 4. Read −9999 as missing.
library(here)
library(readr)
library(dplyr)

read_dd <- function(zip_file) {

  keep <- c("TIMESTAMP", "TA_F", "SW_IN_F", "VPD_F", "P_F",
            "NETRAD", "G_F_MDS", "H_F_MDS", "H_F_MDS_QC", "LE_F_MDS", "LE_F_MDS_QC",
            "NEE_VUT_REF", "NEE_VUT_REF_QC", "GPP_NT_VUT_REF", "RECO_NT_VUT_REF")

  file_name <- tools::file_path_sans_ext(basename(zip_file))
  site_name <- strsplit(file_name, "_")[[1]][2]

  dd_name <- grep("FLUXMET_DD", unzip(zip_file, list = TRUE)$Name, value = TRUE)
  stopifnot(length(dd_name) == 1)

  out_dir <- here("data", "raw", "unzipped")
  unzip(zip_file, files = dd_name, exdir = out_dir)

  read_csv(file.path(out_dir, dd_name),
           na = "-9999",
           col_select = any_of(keep),
           col_types = cols(TIMESTAMP = "c", .default = "d")) |>
    mutate(time = as.Date(TIMESTAMP, format = "%Y%m%d"),
           site = site_name) |>
    select(-TIMESTAMP)
}

zip_files <- here("data", "raw", c(
  "AMF_US-Bi2_FLUXNET_2017-2025_v1.3_r1.zip",
  "ICOS_SE-Svb_FLUXNET_2014-2026_v1.3_r1.zip",
  "TERN_AU-Lit_FLUXNET_2015-2025_v1.3_r1.zip"
))
stopifnot(length(zip_files) > 0)   # bricht mit klarer Meldung ab, statt still ein leeres Objekt zu erzeugen

dd_all <- lapply(zip_files, read_dd) |> bind_rows()

min(dd_all$GPP_NT_VUT_REF, na.rm = T) # gibt noch -9999

dd_all$GPP_NT_VUT_REF[which(dd_all$GPP_NT_VUT_REF == -9999)] <- NA
min(dd_all$GPP_NT_VUT_REF, na.rm = T)

### im Objekt dd_all befinden sich jetzt alle  GPP Turmdaten!

# 2. Match the time step: Modis: 16 days!

ndvi <- read.csv("data/external/modis/modis_vi_my_sites.csv", header= TRUE)
Soils <- read.csv("data/external/soilgrids/soilgrids_my_sites.csv", header= TRUE)

# filtering for the the three sites and properties that I need
ndvi <- ndvi[ndvi$site_id== c("AU-Lit", "SE-Svb", "US-Bi2"),]

Soils <- Soils[Soils$site_id %in% c("AU-Lit", "SE-Svb", "US-Bi2"), ]
Nitrogen <- Soils[Soils$property == "nitrogen", ]

# join GPP and NDVI
dd_all <- dd_all |> rename(site_id = site)
ndvi <- ndvi |> mutate(date = as.Date(date))

dd_16 <- dd_all |>
  left_join(select(ndvi, site_id, date, ndvi, evi),
            join_by(site_id, closest(time >= date))) |>
  filter(time - date < 16) |>               # nur Tage innerhalb des Fensters
  group_by(site_id, date) |>
  summarise(across(c(TA_F, SW_IN_F, VPD_F, NETRAD, LE_F_MDS,
                     NEE_VUT_REF, GPP_NT_VUT_REF, RECO_NT_VUT_REF),
                   ~ mean(.x, na.rm = TRUE)),
            P_F    = sum(P_F, na.rm = TRUE),   # Niederschlag: Summe statt Mittel
            ndvi   = first(ndvi),
            evi    = first(evi),
            n_days = n(),
            .groups = "drop")


# -------------------------------------------------------------------
## Part D: Test your question

# 1. Figure that answers your question directly
library(dplyr)
library(tidyr)
library(ggplot2)
library(lubridate)

site_ids <- c("AU-Lit", "SE-Svb", "US-Bi2")

plot_df <- dd_16 |>
  filter(site_id %in% site_ids) |>
  mutate(date = as.Date(date),
         site_id = factor(site_id, levels = site_ids))

x_range <- range(plot_df$date, na.rm = TRUE)
yrs <- (year(x_range[1]) - 1):year(x_range[2])

base <- expand_grid(site_id = factor(site_ids, levels = site_ids), yr = yrs)

seasons <- bind_rows(
  mutate(base, start = make_date(yr, 12, 1), end = make_date(yr + 1, 3, 1), period = "DJF"),
  mutate(base, start = make_date(yr, 6, 1),  end = make_date(yr, 9, 1),     period = "JJA")
) |>
  mutate(south  = site_id == "AU-Lit",
         season = case_when(period == "JJA" & !south ~ "Summer",
                            period == "DJF" &  south ~ "Summer",
                            TRUE                     ~ "Winter"))

k <- max(plot_df$GPP_NT_VUT_REF, na.rm = TRUE) / max(plot_df$evi, na.rm = TRUE)

ggplot() +
  geom_rect(data = seasons,
            aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf, fill = season),
            alpha = 0.25) +
  geom_line(data = plot_df,
            aes(date, GPP_NT_VUT_REF, colour = "GPP"), linewidth = 0.4) +
  geom_line(data = filter(plot_df, !is.na(evi)),
            aes(date, evi * k, colour = "EVI"), linewidth = 0.6) +
  facet_wrap(~ site_id, ncol = 1) +
  scale_y_continuous(name = expression(GPP~(g~C~m^-2~d^-1)),
                     sec.axis = sec_axis(~ . / k, name = "EVI")) +
  scale_colour_manual(NULL, values = c(GPP = "olivedrab", EVI = "firebrick")) +
  scale_fill_manual(NULL, values = c(Summer = "gold", Winter = "skyblue")) +
  coord_cartesian(xlim = x_range, expand = FALSE) +
  labs(x = "Date") +
  theme_bw() +
  theme(legend.position = "bottom",
        strip.background = element_blank(),
        strip.text = element_text(face = "bold", hjust = 0))

# 2. numbers that summarizes the answer
# 2.1 Correlation of GPP and EVI per hour

library(dplyr)

site_ids <- c("AU-Lit", "SE-Svb", "US-Bi2")

cor_site <- dd_16 |>
  filter(site_id %in% site_ids) |>
  group_by(site_id) |>
  group_modify(~ {
    ct <- cor.test(.x$GPP_NT_VUT_REF, .x$evi)   # NA-Paare werden automatisch entfernt
    tibble(n  = unname(ct$parameter) + 2,
           r  = unname(ct$estimate),
           p  = ct$p.value,
           lo = ct$conf.int[1],
           hi = ct$conf.int[2])
  }) |>
  ungroup()

cor_site # Korrelationskoeffizienten r, den p-Wert und das 95-%-Konfidenzintervall.

N_site <- Nitrogen |>
  group_by(site_id) |>
  summarise(N_top = mean(mean, na.rm = TRUE))

res <- left_join(cor_site, N_site, by = "site_id")
res

library(ggplot2)

ggplot(res, aes(N_top, r, label = site_id)) +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0, colour = "grey60") +
  geom_point(size = 3) +
  geom_text(nudge_y = 0.05, hjust = 0.5) +
  labs(x = "Mittlerer Stickstoff 0-30 cm", y = "Korrelation GPP-EVI (r)") +
  theme_bw()




# Einschränkungen: 

# 3. State n: how many towers, years, days or data points the number rests on.
# 3 Towers, total range: 2023-2026, differnt per tower, 16 days means, evi pixel grid ca 2 x 2 km

# 4. TABLE THAT describes my data set
library(dplyr)

site_means <- dd_16 |>
  group_by(site_id) |>
  summarise(GPP_mean = mean(GPP_NT_VUT_REF, na.rm = TRUE),
    EVI_mean = mean(evi, na.rm= TRUE),
    P_sum = sum(P_F, na.rm= TRUE), 
    Temp_mean = mean(TA_F, na.rm = TRUE)
  )

site_means
