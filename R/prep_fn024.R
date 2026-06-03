#' Standardize GLIS creel table columns for CREESYS calculations
#'
#' Renames and reformats columns in GLIS FN-standard tables to align with
#' CREESYS calculation requirements.
#' FN024 is from the Great Lakes Sport Creel Template 2 v3.2 (SCT2)
#'
#' @param fn024 A data frame: period-of-day definitions table (SC024).
#' @return Prepared tables:  FN024.
#' @export


prep_fn024 <- function(fn024) {

  #align FN024 column formats
  fn024_prep <- fn024 %>%
    dplyr::mutate(SSN=as.character(SSN),
                  DTP=as.character(DTP),
                  PRD=as.character(PRD),
                  PRD_DUR=abs(as.numeric(PRD_DUR)))

  print("The FN024 table has successfully been prepped.")

  #Return the dataset
  return(fn024_prep)
  }

