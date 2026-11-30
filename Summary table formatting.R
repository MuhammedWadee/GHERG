library(readxl); library(dplyr); library(knitr)

summary_table <- read_excel(
  "C:/Users/Muhammed/OneDrive/GHERG PTLD study summaries.xlsx",
  sheet = 1)

tab <- summary_table |>
  select(Title = title, Indicators, `Sample size`, `Key findings`)

tab[is.na(tab)] <- ""

html <- kable(tab, format = "html", table.attr = 'border="1" cellspacing="0" cellpadding="4" style="border-collapse:collapse; font-family:Arial; font-size:10pt;"')

writeLines(c("<html><body>", html, "</body></html>"), "study_table.doc")

names(summary_table) %>% write_clip()

library(dplyr); library(stringr)

summary_table <- summary_table %>%
  mutate(
    first_author = authors %>%
      str_split_fixed(";|,| and ", n = 2) %>%   # split at first separator
      .[, 1] %>%
      str_trim(),
    title_author = if_else(str_detect(authors, ";|,| and "),
                           paste0(title, " (", first_author, " et al.)"),
                           paste0(title, " (", first_author, ")"))
  )

library(dplyr); library(stringr)

summary_table <- summary_table %>%
  mutate(Indicators = Indicators %>%
           str_replace_all("(\\\\r)?\\\\n", ", ") %>%   # literal text "\r\n"
           str_replace_all("\r?\n", ", ") %>%            # real line breaks
           str_squish())

summary_table %>% select(authors, first_author, title_author) %>% head(10)

summary_table %>%
  mutate(Number = row_number()) %>%
  select(Number, `Title (author)` = title_author, year, Province, Indicators) %>%
  write_clip()