install.packages(c("bibliometrix","tidyverse","revtools","stringr","writexl","readr","biblioshiny"))

install.packages(
  "openxlsx",
  repos = "https://cloud.r-project.org",
  dependencies = TRUE,
  type = "binary"
)

packageVersion("openxlsx")


library(openxlsx)
library(bibliometrix)
library(tidyverse)
library(revtools)
library(stringr)
library(writexl)
library(readxl)
library(dplyr)



# Data Load

pubmed <- convert2df("Data/PubMed.nbib",dbsource = "pubmed",format = "pubmed")
pubmed$DATABASE <- "PubMed"

openalex <- read_csv("Data/OpenAlex.csv", show_col_types = FALSE)
openalex$DATABASE <- "OpenAlex"

cochrane <- read_bibliography("Data/Cochrane.ris")
cochrane$DATABASE <- "Cochrane"

cat("PubMed records:", nrow(pubmed), "\n")
cat("OpenAlex records:", nrow(openalex), "\n")
cat("Cochrane records:", nrow(cochrane), "\n")

total_records <- nrow(pubmed) +  nrow(openalex) +  nrow(cochrane)
cat("Total records:", total_records)


# Data Cleaning

standardise_records <- function(data, database) {
  
  data <- as.data.frame(data)
  pick_column <- function(candidates) {
    matched <- match(
      tolower(candidates),
      tolower(names(data))
    )
    
    matched <- matched[!is.na(matched)]
    
    if (length(matched) == 0) {
      return(rep(NA_character_, nrow(data)))
    }
    
    as.character(data[[matched[1]]])
  }
  
  data.frame(
    DATABASE = database,
    
    TI = pick_column(c("TI", "title")),
    AU = pick_column(c("AU", "author", "authors")),
    PY = pick_column(c("PY", "publication_year", "year")),
    DI = pick_column(c("DI", "doi")),
    AB = pick_column(c("AB", "abstract")),
    SO = pick_column(c("SO", "journal", "source")),
    DE = pick_column(c("DE", "keywords", "author_keywords")),
    C1 = pick_column(c("C1", "affiliations")),
    PMID = pick_column(c("PMID", "pmid")),
    
    stringsAsFactors = FALSE
  )
}

pubmed_std <- standardise_records(pubmed, "PubMed")
openalex_std <- standardise_records(openalex, "OpenAlex")
cochrane_std <- standardise_records(cochrane, "Cochrane")


all_records <- bind_rows(
  pubmed_std,
  openalex_std,
  cochrane_std
)

nrow(all_records)


all_records <- all_records %>%
  mutate(
    DI = str_to_lower(
      str_remove(
        str_trim(DI),
        "^https?://(dx\\.)?doi\\.org/"
      )
    ),
    
    PMID = str_trim(PMID),
    
    TI = str_squish(TI),
    
    TITLE_clean = str_to_lower(TI) %>%
      str_replace_all("[[:punct:]]", " ") %>%
      str_squish()
  )


# Prioritise PubMed, then OpenAlex, then Cochrane

deduplicated <- all_records %>%
  mutate(
    DOI_clean = na_if(DI, ""),
    PMID_clean = na_if(PMID, ""),
    TITLE_clean = na_if(TITLE_clean, "")
  ) %>%
  arrange(
    factor(DATABASE,
           levels = c("PubMed", "OpenAlex", "Cochrane"))
  ) %>%
  distinct(DOI_clean, .keep_all = TRUE) %>%
  distinct(PMID_clean, .keep_all = TRUE) %>%
  distinct(TITLE_clean, .keep_all = TRUE)


cat("Original records:", nrow(all_records), "\n")
cat("After deduplication:", nrow(deduplicated), "\n")
cat("Duplicates removed:", nrow(all_records) - nrow(deduplicated))

deduplicated <- all_records %>%
  mutate(
    DOI_clean = na_if(DI, ""),
    PMID_clean = na_if(PMID, ""),
    TITLE_clean = na_if(TITLE_clean, "")
  ) %>%
  arrange(
    factor(DATABASE,
           levels = c("PubMed", "OpenAlex", "Cochrane"))
  ) %>%
  distinct(DOI_clean, .keep_all = TRUE) %>%
  distinct(PMID_clean, .keep_all = TRUE) %>%
  distinct(TITLE_clean, .keep_all = TRUE)

write_xlsx(deduplicated,"Output/Deduplicate Records.xlsx")



print(names(deduplicated))

screening_data <- deduplicated %>%
  mutate(
    Record_ID = paste0("REC_", sprintf("%03d", row_number())),
    
    Screening_Decision = "",
    Exclusion_Reason = "",
    Reviewer_Comments = ""
  )

screening_data <- screening_data %>%
  select(
    Record_ID,
    DATABASE,
    TI,
    AU,
    PY,
    SO,
    AB,
    DE,
    DI,
    PMID,
    Screening_Decision,
    Exclusion_Reason,
    Reviewer_Comments,
    everything()
  )

write.xlsx(
  screening_data,
  file = "Output/Title Abstract Articles (All).xlsx",
  overwrite = TRUE,
  asTable = TRUE,
  freezePane = TRUE,
  filters = TRUE
)

cat("Total records:", nrow(screening_data), "\n")
cat("Total columns:", ncol(screening_data), "\n")


wb <- loadWorkbook(
  "Output/Title Abstract Articles (All).xlsx"
)

sheet <- "Sheet 1"

decision_col <- which(
  names(screening_data) == "Screening_Decision"
)

dataValidation(
  wb,
  sheet = sheet,
  cols = decision_col,
  rows = 2:(nrow(screening_data) + 1),
  type = "list",
  value = '"Include,Exclude,Maybe"'
)

saveWorkbook(
  wb,
  "Output/Title Abstract Articles (All).xlsx",
  overwrite = TRUE
)



screened <- read_excel("Output/Title Abstract Articles (Final).xlsx")

screened <- screened %>%
  mutate(
    Screening_Decision = tolower(
      trimws(as.character(Screening_Decision))
    )
  )

included <- screened %>%
  filter(Screening_Decision %in% c("include", "included"))

excluded <- screened %>%
  filter(Screening_Decision %in% c("exclude", "excluded"))

maybe <- screened %>%
  filter(Screening_Decision %in% c("maybe", "uncertain"))

cat("Total records:", nrow(screened), "\n")
cat("Included:", nrow(included), "\n")
cat("Excluded:", nrow(excluded), "\n")
cat("Maybe:", nrow(maybe), "\n")
cat("Not yet screened:",
    sum(is.na(screened$Screening_Decision) |
          screened$Screening_Decision == ""), "\n")


write_xlsx(
  list(
    Included = included,
    Excluded = excluded,
    Maybe = maybe
  ),
  "Output/Screening Results (Include).xlsx"
)


# Biblioshiny


data <- read_excel("Output/Title Abstract Articles (Final).xlsx")

final_data <- data %>%
  filter(
    str_to_lower(trimws(Screening_Decision)) == "include"
  )

final_data <- final_data %>%
  mutate(
    DI = str_trim(as.character(DI)),
    TI = str_squish(as.character(TI)),
    AU = str_squish(as.character(AU))
  )

missing_report <- final_data %>%
  summarise(
    Total_Records = n(),
    Missing_Title = sum(is.na(TI) | TI == ""),
    Missing_Authors = sum(is.na(AU) | AU == ""),
    Missing_Year = sum(is.na(PY)),
    Missing_DOI = sum(is.na(DI) | DI == "")
  )

print(missing_report)

write_xlsx(final_data,"Output/Final Bibliographic Dataset.xlsx")

get_field <- function(data, candidates) {
  
  matched <- match(
    tolower(candidates),
    tolower(names(data))
  )
  
  matched <- matched[!is.na(matched)]
  
  if (length(matched) == 0) {
    return(rep(NA_character_, nrow(data)))
  }
  
  as.character(data[[matched[1]]])
}

if (!"Screening_Decision" %in% names(screened)) {
  stop("Screening_Decision column was not found.")
}

included <- screened %>%
  filter(
    str_to_lower(str_trim(as.character(Screening_Decision))) == "include"
  )

cat("Total screened records:", nrow(screened), "\n")
cat("Included records:", nrow(included), "\n")

M <- data.frame(
  AU = get_field(included, c("AU", "Author", "authors")),
  TI = get_field(included, c("TI", "Title", "title")),
  SO = get_field(included, c("SO", "journal", "source")),
  PY = get_field(included, c("PY", "Year", "publication_year", "year")),
  AB = get_field(included, c("AB", "abstract")),
  DE = get_field(included, c("DE", "keywords", "author_keywords")),
  ID = get_field(included, c("ID", "keywords_plus")),
  DI = get_field(included, c("DI", "DOI", "doi")),
  C1 = get_field(included, c("C1", "affiliations")),
  CR = get_field(included, c("CR", "cited_references")),
  DT = get_field(included, c("DT", "document_type")),
  TC = get_field(included, c("TC", "citation_count")),
  LA = get_field(included, c("LA", "language")),
  DB = get_field(included, c("DATABASE", "DB", "database")),
  stringsAsFactors = FALSE
)

M$PY <- suppressWarnings(as.numeric(M$PY))
M$TC <- suppressWarnings(as.numeric(M$TC))

M$SR <- ifelse(
  !is.na(M$DI) & M$DI != "",
  M$DI,
  paste0("REC_", seq_len(nrow(M)))
)

rownames(M) <- M$SR
class(M) <- c("bibliometrixDB", "data.frame")

save(M,file = "Output/Collection.RData")


biblioshiny()
