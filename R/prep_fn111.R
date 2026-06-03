#' Standardize GLIS creel table columns for CREESYS calculations
#'
#' Renames and reformats columns in GLIS FN-standard tables to align with
#' CREESYS calculation requirements.
#' FN111 is from the Great Lakes Sport Creel Template 2 v3.2 (SCT2)
#'
#' @param fn111 A data frame: creel log header table (SC111).
#' @return Prepared tables:  FN111.
#' @export


prep_fn111 <- function(fn111) {

  #Rename WEATHER_EFFECT & SUBSPACE column in FN111
  fn111_prep <- fn111 %>%
    dplyr::rename(WEATHER = WEATHER_EFFECT,
                  AREA = SUBSPACE)

  print("The FN111 table has successfully been prepped.")

  #Return the dataset
  return(fn111_prep)
    }
