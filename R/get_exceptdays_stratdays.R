#' Calculate exception days and stratum day totals
#'
#' Computes the total number of possible sampling days per stratum, adjusting
#' for exception days (FN025; e.g. holidays treated as weekends). Validates
#' that seasonal strata in FN022 have no date gaps and that all seasons are
#' represented in FN023. Required for both project-wide and subspace effort
#' estimation.
#'
#' @param fn022 A data frame: season definitions (SSN_DATE0, SSN_DATE1).
#' @param fn023 A data frame: day-type definitions per season (DTP, DOW_LST).
#' @param fn025 A data frame: exception days (DATE, DTP1). Pass an empty
#'   data frame or NULL if no exception days exist.
#' @return A named list with elements \code{EXCEPTDAYS} and \code{STRATDAYS}.
#' @export

get_exceptdays_stratdays <- function(fn022, fn023, fn025 = NULL) {

  # Restrict data to only required fields
  fn022 <- fn022 %>% dplyr::select(PRJ_CD, SSN, SSN_DATE0, SSN_DATE1)
  fn023 <- fn023 %>% dplyr::select(PRJ_CD, SSN, DTP, DOW_LST)
  fn025 <- fn025 %>% dplyr::select(PRJ_CD, DATE, DTP1)  # <-- assign back

  # Validation to check for gaps in SSN strata
  VAL <- fn022 %>%
    mutate(SSN_DATE0 = as.Date(SSN_DATE0, format = "%Y-%m-%d"),
           SSN_DATE1 = as.Date(SSN_DATE1, format = "%Y-%m-%d")) %>%
    arrange(PRJ_CD, SSN_DATE0) %>%
    group_by(PRJ_CD) %>%
    mutate(SSN_CHECK = ifelse((SSN_DATE1 + 1) != dplyr::lead(SSN_DATE0), "ISSUE", "OK"),
           SSN_CHECK = ifelse(is.na(SSN_CHECK), "OK", SSN_CHECK))

  if (any(VAL$SSN_CHECK == "ISSUE")) {
    stop("There is a gap between between the seasonal strata.")
  }

  # Merge the FN022 and FN023 tables
  SSN_DAYS <- merge(fn022, fn023, all.x = TRUE, all.y = TRUE)

  # Validation to check that FN023 contains all seasons in FN022
  if (any(is.na(SSN_DAYS$DTP))) {
    stop("There are missing SSN values in the FN023 table.")
  }

  # Merge the new table with the FN025 table
  EXCEPTDAYS <- merge(SSN_DAYS, fn025, all.x = TRUE)

  EXCEPTDAYS <- EXCEPTDAYS %>%
    mutate(SSN_DATE0 = as.Date(SSN_DATE0, format = "%Y-%m-%d"),
           SSN_DATE1 = as.Date(SSN_DATE1, format = "%Y-%m-%d"),
           DATE = as.Date(DATE, format = "%Y-%m-%d"),
           m025 = ifelse(DATE >= SSN_DATE0 & DATE <= SSN_DATE1, ifelse(DTP1 == DTP, 1, -1), 0),
           m025 = ifelse(is.na(DATE), 0, m025),
           DTP1 = ifelse(is.na(DTP1), 2, DTP1))%>%
    group_by(PRJ_CD, SSN, SSN_DATE0, SSN_DATE1, DTP, DTP1, DOW_LST)%>%
    summarise(m025 = sum(m025), .groups = "drop")%>%
    dplyr::select(PRJ_CD, SSN, SSN_DATE0, SSN_DATE1, DTP, DTP1, DOW_LST, m025)


  # Calculate the number of STRAT_DAYS
  # i.e. all possible STRAT_DAYS in survey period, not just # of STRAT_DAYS sampled
  STRATDAYS <- EXCEPTDAYS %>%
    mutate(Days   = as.numeric((SSN_DATE1 - SSN_DATE0) + 1),
           FWeeks = as.integer(Days / 7),
           ExDays = Days - FWeeks * 7,
           FWeek1 = SSN_DATE1 - ExDays,
           DOW0   = as.numeric(format(FWeek1, '%w')) + 1) %>%
    mutate(Su = ifelse(grepl("1", DOW_LST, fixed=TRUE),
                       FWeeks + ifelse((DOW0 + ExDays) > 7, 1, 0), 0),
           Mo = ifelse(grepl("2", DOW_LST, fixed=TRUE),
                       FWeeks + ifelse(DOW0 < 2 & (DOW0 + ExDays) >= 2 | DOW0 > 2 & (DOW0 + ExDays) >= 9, 1, 0), 0),
           Tu = ifelse(grepl("3", DOW_LST, fixed=TRUE),
                       FWeeks + ifelse(DOW0 < 3 & (DOW0 + ExDays) >= 3 | DOW0 > 3 & (DOW0 + ExDays) >= 10, 1, 0), 0),
           We = ifelse(grepl("4", DOW_LST, fixed=TRUE),
                       FWeeks + ifelse(DOW0 < 4 & (DOW0 + ExDays) >= 4 | DOW0 > 4 & (DOW0 + ExDays) >= 11, 1, 0), 0),
           Th = ifelse(grepl("5", DOW_LST, fixed=TRUE),
                       FWeeks + ifelse(DOW0 < 5 & (DOW0 + ExDays) >= 5 | DOW0 > 5 & (DOW0 + ExDays) >= 12, 1, 0), 0),
           Fr = ifelse(grepl("6", DOW_LST, fixed=TRUE),
                       FWeeks + ifelse(DOW0 < 6 & (DOW0 + ExDays) >= 6 | DOW0 > 6 & (DOW0 + ExDays) >= 13, 1, 0), 0),
           Sa = ifelse(grepl("7", DOW_LST, fixed=TRUE),
                       FWeeks + ifelse(DOW0 < 7 & (DOW0 + ExDays) >= 7, 1, 0), 0)) %>%
    mutate(nDAYS = Su + Mo + Tu + We + Th + Fr + Sa,
           STRAT_DAYS = nDAYS + m025)

  # Standardize the field order for STRATDAYS
  STRATDAYS <- STRATDAYS %>%
    arrange(PRJ_CD, SSN, DTP) %>%
    rename(sFN025 = m025) %>%
    dplyr::select(PRJ_CD, SSN, DTP, DOW_LST, SSN_DATE0, FWeek1, SSN_DATE1,
                  DOW0, Days, FWeeks, ExDays, Su, Mo, Tu, We, Th, Fr, Sa,
                  nDAYS, sFN025, STRAT_DAYS)

  print("The datasets EXCEPTDAYS and STRATDAYS have been created successfully.")

  #Return the datasets
  return(list("EXCEPTDAYS" = EXCEPTDAYS,
              "STRATDAYS" = STRATDAYS))

  }

