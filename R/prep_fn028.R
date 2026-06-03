#' Standardize GLIS creel table columns for CREESYS calculations
#'
#' Renames and reformats columns in GLIS FN-standard tables to align with
#' CREESYS calculation requirements.
#' FN028 is from the Great Lakes Sport Creel Template 2 v3.2 (SCT2)
#'
#' @param fn028 A data frame: sampling methodology table (SC028).
#' @return Prepared tables:  FN028.
#' @export


prep_fn028 <- function(fn028, clf) {

  #align FN028 column & add YEAR column
  fn028_prep <- fn028 %>%
    dplyr::mutate(MODE = as.character(MODE), #change from numeric to character
                  YEAR = first(clf$YEAR))

  print("The FN028 table has successfully been prepped.")

  return(fn028_prep)
  }
