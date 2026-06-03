#' Standardize GLIS creel table columns for CREESYS calculations
#'
#' Renames and reformats columns in GLIS FN-standard tables to align with
#' CREESYS calculation requirements.
#' FN121 is from the Great Lakes Sport Creel Template 2 v3.2 (SCT2)
#'
#' @param fn121 A data frame: angler interview header table (SC121).
#' @return Prepared tables:  FN121.
#' @export


prep_fn121 <- function(fn121) {

  fn121_prep <- fn121 %>%
    dplyr::rename(AREA = SUBSPACE) %>%
    dplyr::mutate(DATE = as.Date(EFFDT0, format = "%Y-%m-%d"),
                  SAMA = as.numeric(SAMA),
                  YEAR = year(DATE),
                  MODE = as.character(MODE))

  print("The FN121 table has successfully been prepped.")

  #Return the dataset
  return(fn121_prep)
}
