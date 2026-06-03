#' Standardize GLIS creel table columns for CREESYS calculations
#'
#' Renames and reformats columns in GLIS FN-standard tables to align with
#' CREESYS calculation requirements.
#' FN026 is from the Great Lakes Sport Creel Template 2 v3.2 (SCT2)
#'
#' @param fn026 A data frame: subspace definitions table (SC026).
#' @return Prepared tables:  FN026.
#' @export
#'

prep_fn026 <- function(fn026) {

  fn026_prep <- fn026 %>%
    dplyr::rename(AREA = SUBSPACE)

  print("The FN026 table has successfully been prepped.")

   #Return the dataset
  return(fn026_prep)

}
