library(readxl); library(dplyr); library(tidyr); library(stringr)
library(sf); library(ggplot2); library(geodata)

# 1. Boundaries first
za <- gadm("ZAF", level = 1, path = tempdir()) |> st_as_sf()
province_list <- za$NAME_1

# Pattern accepts "KwaZulu-Natal", "KwaZulu Natal", "KwaZuluNatal"
pattern <- province_list |>
  str_replace_all("[- ]", "[- ]?") |>
  paste(collapse = "|") |>
  regex(ignore_case = TRUE)

# Map any matched text back to the GADM name
to_gadm <- function(x) {
  key <- function(s) str_remove_all(tolower(s), "[- ]")
  province_list[match(key(x), key(province_list))]
}

Studies <- read_excel(
  "C:/Users/Muhammed/OneDrive/GHERG PTLD study summaries.xlsx",
  sheet = 2)

# 2-3. One row per study-province
studies <- Studies |>
  rename(n = `Sample size`, province_raw = Province) |>
  mutate(study_id = row_number(),                    # 5
         n = readr::parse_number(as.character(n)),   # "1,200" -> 1200
         province = str_extract_all(province_raw, pattern)) |>
  unnest(province, keep_empty = TRUE) |>
  mutate(province = to_gadm(province)) |>
  distinct(study_id, province, .keep_all = TRUE)

# Check rows with no province match (national or typo)
studies |> filter(is.na(province)) |> select(study_id, province_raw)

k_unmapped <- studies |> filter(is.na(province)) |>
  distinct(study_id) |> nrow()

summ <- studies |>
  filter(!is.na(province)) |>
  group_by(province) |>
  summarise(n_studies = n_distinct(study_id),
            n_part = sum(n, na.rm = TRUE))

# 4. Correct join
map_df <- za |>
  left_join(summ, by = c("NAME_1" = "province")) |>
  mutate(n_studies = coalesce(n_studies, 0L),
         lab = ifelse(n_studies > 0,
                      paste0(n_studies, "\n(n=", n_part, ")"), "0"))

ggplot(map_df) +
  geom_sf(aes(fill = n_studies), colour = "white", linewidth = 0.4) +
  geom_sf_text(aes(label = lab), size = 3) +
  scale_fill_distiller(palette = "Blues", direction = 1, name = "Studies") +
  labs(caption = paste0("+ ", k_unmapped, " national studies not mapped")) +
  theme_void() +
  labs(title = "Distribution of PTLD studies in South Africa, by province",
       subtitle = "Fill = number of studies; label = studies (participants)",
       caption = paste0("+ ", k_unmapped, " national studies not mapped"))+
  theme(plot.title = element_text(face = "bold", hjust = 0.5),
        plot.subtitle = element_text(hjust = 0.5))

ggsave("ptld_map.png", width = 7, height = 6, dpi = 300)