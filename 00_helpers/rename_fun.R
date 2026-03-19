rename_param <- c(
  T.A = "GDD_sum_SOL0_QUANT_AVE05",
  T.B = "GDD_sum_SOL4_QUANT_AVE00",
  T.C = "GDD_sum_SOL0_QUANT_AVE00",
  T.D = "CDD_sum_SOL4_QUANT_AVE15",
  T.E = "CDD_sum_D30_QUANT_AVE15",
  DROUGHT = "CLIM_BALANCE3",
  AWC = "SUM_AWC_ADJUSTED_ALL"
  )

rename_species_en <- c(
  "FS" = "Beech",
  "LD" = "Larch",
  "TC" = "Linden"
)

rename_species <- c(
  "FS" = "Fagus sylvatica",
  "LD" = "Larix decidua",
  "TC" = "Tilia cordata"
)

rename_species_abbr <- c(
  "FS" = "Fagus",
  "LD" = "Larix",
  "TC" = "Tilia"
)

# Helper function for renaming
rename_fun <- function(data) {
  data %>%
    rename(!!!syms(rename_param))
}
