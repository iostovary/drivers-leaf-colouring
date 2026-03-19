### BASIC SETUP###

# LIBRARIES ####
lib_standard <- c(
  "DT",         # Create dynamic tables
  "GGally",     # Quick pairs plots
  "janitor",    # Clean white space
  "knitr",      # Print tables
  "rbbt",       # Citing from Zotero
  "plotly",     # Interactive plots
  "ggrepel",    # Nudged graph labels
  "ggplot2",    # Data visualization
  "readxl",     # Read Excel files
  "openxlsx",   # Create Excel workbooks
  "data.table", # Wild cards (%like%)
  "lubridate",  # For dynamic timestamp
  "tidyverse"   # Core packages for data science
)

lapply(lib_standard, library, character.only = TRUE)

# install packages if not yet installed
install_if_missing <- function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg)
  }
}

lapply(lib_standard, install_if_missing)
lapply(lib_standard, library, character.only = TRUE)

get_custom_bibtex <- function(lib_name) {
  # Get the citation information for the package
  cit <- citation(lib_name)
  # Use the first citation if there are multiple options for one library, e.g. knitr
  first_cit <- cit[[1]]
  # Convert to BibTeX format
  bibtex_entry <- toBibtex(first_cit)
  # Modify BibTeX entry to use the package name as the citation key
  bibtex_entry[[1]] <- paste0("@software{", lib_name, ",")
  
  return(bibtex_entry)
}

package_fun <- function(libraries, topic){
  # save packages to object
  lib_string <- c(paste0(libraries))
  # load packages
  lapply(lib_string, library, character.only = TRUE)
  # get citation for each package
  bib_entries <- lapply(lib_string, get_custom_bibtex)
  # write citations to a .bib file
  writeLines(unlist(bib_entries), paste0(location, "/lib_citations_", topic ,".bib"))
}

package_fun(lib_standard, "standard")

# R-Version ####
# generate citation for R version that was used for modelling
cit <- citation()
# Use the first citation if there are multiple options for one library, e.g. knitr
first_cit <- cit[[1]]
# Convert to BibTeX format
bibtex_entry <- toBibtex(first_cit)
# Modify BibTeX entry to use the package name as the citation key
bibtex_entry[[1]] <- paste0("@software{R_core_team,")
writeLines(bibtex_entry, paste0(location, "/lib_citations_R.bib"))


# Final Model ####
final <- "a"

# PLOT THEMES ####
theme_report <- function(angle = 0, legend.position = "right", hjust = 0, axis.text.size = 11, border.color = "red", border.width = 0) {
  theme(
    axis.text = element_text(size = axis.text.size, hjust = hjust),
    axis.title = element_text(size = 14),
    axis.title.y = element_text(vjust = 2),
    axis.title.x = element_text(vjust = -0.4),
    legend.text = element_text(size = 11),
    legend.title = element_blank(),
    # legend.background = element_rect(colour = "#BFBFBF", fill = 'white'),
    # legend.key = element_rect(fill = "white"),
    panel.background = element_rect(colour = "#BFBFBF", fill = "transparent", color = if (border.width > 0) border.color else NA, linewidth = border.width),
    panel.grid = element_line(color = "#DBDBDB", size = 0.7),
    legend.position = legend.position,
    axis.text.x = element_text(vjust = 0.5, hjust = hjust, angle = angle),
    plot.background = element_rect(color = if (border.width > 0) border.color else NA, fill = "transparent", linewidth = border.width),
    legend.key = element_blank(),
    legend.background = element_blank()
  )
}

theme_poster <- function (angle = 0, legend.position = "right", hjust = 0, axis.text.size = 20, plot.margin = margin(1, 1, 1, 1, "cm"), legend.text=element_text(size = 12), strip.text = element_text(size = 20)) {
  theme(axis.text = element_text(size = axis.text.size),
        axis.title = element_text(size = 20),
        axis.title.y = element_text(vjust = +2),
        axis.title.x = element_text(vjust = -0.4),
        legend.text = legend.text,
        legend.title = element_blank(),
        #legend.background = element_rect(colour = "#BFBFBF", fill = 'white'), # legend bg
        #legend.key = element_rect(fill = "white"),
        panel.background = element_rect(colour = "#BFBFBF", fill = "transparent"),
        panel.grid = element_line(color = "#F2F2F2"),
        axis.text.x = element_text(vjust = 0.5, hjust = hjust, angle = angle),
        legend.position = legend.position,
        plot.margin = plot.margin,
        strip.text = strip.text,
        legend.key = element_blank(),
        legend.background = element_blank()
  )
}

source(paste0(location, "/00_helpers/rename_fun.R"))

# SUBSETS FOR CONSISTENCY CHECKS ####
site_subset <- c("ADB_FS","SEW_FS", "CHT_FS", "SLN_FS", "ENB_FS", "VSA_FS")

site_subset_raw <- c("ADB","SEW", "CHT", "SLN", "ENB", "VSA")

# SHORTCUTS FOR FORMATTING ####
species_color_scale <- function(lang = "latin") {
  species_names <- list(
    latin = c("FS" = "Fagus sylvatica", "LD" = "Larix decidua", "TC" = "Tilia cordata"),
    english = c("FS" = "Beech", "LD" = "Larch", "TC" = "Linden"),
    german = c("FS" = "Buche", "LD" = "Lärche", "TC" = "Linde"),
    short = c("FS" = "FS", "LD" = "LD", "TC" = "TC")  # Just return short codes
  )
  
  colors <- c("FS" = "#6C8ED4", "LD" = "#99AA22", "TC" = "#FFC83D")
  
  list(
    scale_color_manual(values = colors, labels = species_names[[lang]], na.translate = FALSE),
    scale_fill_manual(values = colors, labels = species_names[[lang]], na.translate = FALSE)
  )
}

# Labels
label_table <- read.xlsx(paste0(location, "/01_own_data/labels.xlsx"), sheet = "label_table_c2") %>% as.tibble()

# rename labels
label_fun_sim <- function(term, col = "full") {
  label_lookup <- label_table %>%
    select(term, !!sym(col)) %>%
    deframe()
  
  result <- map_chr(term, function(t) {
    if (str_detect(t, ":")) {
      return(str_c(map_chr(str_split(t, ":", simplify = TRUE), ~ label_fun_sim(.x, col)), collapse = ":"))
    }
    
    base_term <- str_extract(t, "(?<=poly\\().*?(?=,|\\))")
    
    poly_suffix <- case_when(
      str_detect(t, "\\)1$") ~ " linear",
      str_detect(t, "\\)2$") ~ " quadratic",
      str_detect(t, "\\)3$") ~ " cubic",
      str_detect(t, "\\)$") ~ ")",
      TRUE ~ ""
    )
    
    poly_prefix <- case_when(
      str_detect(t, "\\)$") ~ "poly(",
      TRUE ~ ""
    )
    
    label <- label_lookup[t] %||% t
    base_label <- label_lookup[base_term] %||% base_term
    
    result_label <- case_when(
      !is.na(base_term) & col == "short" ~ paste0(poly_prefix, base_label, poly_suffix),
      !is.na(base_term) & col == "full" ~ paste0(base_label),
      !is.na(base_term) & col == "category" ~ paste0(base_label),
      !is.na(base_term) & col == "model_eq" ~ paste0(poly_prefix, base_label, poly_suffix),
      !is.na(base_term) & col == "p_table" ~ paste0(poly_prefix, base_label, poly_suffix),
      TRUE ~ label
    )
    
  })
  
  if (col == "category") {
    result <- str_extract(result, "^[^:]+")
  }
  
  return(result)
}

# rename equations
label_stats_fun <- function(term, lookup_table) {
  # Ensure replacements are correctly mapped: names = term, values = model_eq
  replacements <- setNames(lookup_table$model_eq, lookup_table$term)
  
  # Strip unnecessary elements
  term <- str_replace_all(term, "doy ~", "")
  term <- str_replace_all(term, "\\+\\s*1", "")
  term <- str_replace_all(term, "\\:", " : ")
  term <- str_replace_all(term, ",\\s*degree\\s*=\\s*2", "")
  term <- str_replace_all(term, ",\\s*degree\\s*=\\s*3", "")
  term <- str_replace_all(term, "\\)\\s*[12]", ")")
  
  # Debug: print replacements
  #print(replacements)
  
  # Perform variable replacements using the lookup table
  for (i in seq_along(replacements)) {
    term <- str_replace_all(term, fixed(names(replacements)[i]), replacements[i])
  }
  
  term <- str_squish(term)
  return(term)
}
