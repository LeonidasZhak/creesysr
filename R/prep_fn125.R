#' Standardize GLIS creel table columns for CREESYS calculations
#'
#' Renames and reformats columns in GLIS FN-standard tables to align with
#' CREESYS calculation requirements.
#' FN125 is from the Great Lakes Sport Creel Template 2 v3.2 (SCT2)
#'
#' @param fn125 A data frame: species catch table (SC125).
#' @return Prepared tables:  FN125.
#' @export
#'

prep_fn125 <- function(fn121, fn125) {

  # check columns exist in fn121
  required_cols <- c("PRJ_CD", "SAMA", "SAM", "AREA")
  if (!all(required_cols %in% names(fn121))) {
    stop("missing required columns in fn121: ensure fn121 has been prepped.")
  }

  # create object of PRJ_CD, SAMA, & SUBSPACE (AREA)
   area_obj <- fn121 %>%
    dplyr::select(PRJ_CD, SAMA, SAM, AREA)

  fn125_prep <- fn125 %>%
    dplyr::left_join(., area_obj, by = c("PRJ_CD", "SAM"))

  print("The FN125 table has successfully been prepped.")

  #Return the dataset
  return(fn125_prep)
}
