#' Standardize GLIS creel table columns for CREESYS calculations
#'
#' Renames and reformats columns in GLIS FN-standard tables to align with
#' CREESYS calculation requirements.
#'
#' @param fn111 A data frame: creel log header table (SC111).
#' @param fn112 A data frame: creel log activity table (SC112).
#' @param fn028 A data frame: fishing mode definitions table (SC028).
#' @return Prepared tables:  CLF, FN028.
#' @export


prep_CLF <- function(fn111, fn112, fn028) {

  # check columns exist in fn121
  required_cols <- c("WEATHER", "AREA")
  if (!all(required_cols %in% names(fn111))) {
    stop("missing required columns in fn111: ensure fn111 has been prepped.")
  }


  #create creel log form
  CLF <- dplyr::left_join(fn111, fn112, by=c("SAMA", "PRJ_CD"))

  #align creel log form column formats
  CLF <- CLF %>%
    dplyr::mutate(ATYTM0= as.POSIXct(ATYTM0, format="%H:%M"),
                  ATYTM1= as.POSIXct(ATYTM1, format="%H:%M"),
                  ATYCNT=as.numeric(ATYCNT),
                  ITVCNT=as.numeric(ITVCNT),
                  MODE=as.character(MODE),
                  YEAR=year(DATE),
                  DATE = as.Date(DATE))

  #unprepped fn028 -- need CLF to create year column
  fn028 <- fn028 %>%
    dplyr::mutate(MODE = as.character(MODE),
                  YEAR = first(CLF$YEAR))


  #format creel log form for analysis
  CLF <- as.data.frame(CLF) %>%
    dplyr::mutate(
      ATYTM0_hm=as.POSIXct(ATYTM0,format="%H:%M"),#hm subscript means hours minutes
      ATYTM0_hm2=format(ATYTM0_hm, "%H:%M"),
      ATYTM0=hms::parse_hm(ATYTM0_hm2),
      ATYTM1_hm=as.POSIXct(ATYTM1,format="%H:%M"),
      ATYTM1_hm2=format(ATYTM1_hm, "%H:%M"),
      ATYTM1=hms::parse_hm(ATYTM1_hm2),
      ATYCNT=as.numeric(ATYCNT),
      ITVCNT=as.numeric(ITVCNT),
      SAMA=as.numeric(SAMA),
      ITVCNT_hi=as.numeric(ITVCNT),
      ATYCNT_hi=as.numeric(ATYCNT),
      MODE=as.character(MODE)) %>%
    dplyr::left_join(., fn028, by=c("YEAR", "PRJ_CD", "MODE"))


  print("The CLF table has been created successfully.")
  print("The FN028 table has successfully been prepped.")


  #Return the dataset
  return(CLF)

    }
