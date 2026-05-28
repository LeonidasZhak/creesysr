#' Two-stage roving creel effort and activity estimates (FR713)
#' The first step (1) daily estimates per SAMA.

#R_FR713_Daily - calculate daily means of anglers seen, interviewed, & effort

#' @param clf A data frame: prepared creel log form (output of
#'   \code{prep_glis_columns()}).
#' @param fn121 A data frame: prepared interview header table.
#' @param fn024 A data frame: period definitions with PRD_DUR.
#' @param fn026 A data frame: subspace definitions.
#' @param fn028 A data frame: mode definitions.
#' @param stratdays A data frame: STRATDAYS table from
#'   \code{get_exceptdays_stratdays()}.
#' @param pf Character: Either "Y" or "N". Was a proportion of activity attributable to fishing recorded?
#'   Defaults to "N" (i.e. no) (appropriate for summer roving creels without check counts).
#' @param activity_unit Numeric: Either 1 or 2. Indicates the unit of activity counts. 1
#'   refers to count in persons (ATY1), and 2 indicates count refers to groups
#'   of anglers (e.g. boat, ice-hut; ATY2). Defaults to 2.
#' @export()

calc_r_fr713_2stage_step1 <- function(clf, fn121, fn024, fn026, fn028,
                                pf = "N", activity_unit = 2 ) {

  # Validate activity_unit input
  if (!activity_unit %in% c(1, 2)) stop("activity_unit must be 1 or 2")

  # Validate pf input
  if (!pf %in% c("Y", "N"))  stop("pf must be Y or N")

  # Validate pf input
  if (pf == "Y")  stop("pf = Y calculation is not yet supported")


#------- calculate daily means of anglers seen, interviewed, & effort --------
# the prefix R_ indicates "roving"
R_FR713_Daily <- left_join(clf, fn121 , by=c("SAMA", "PRJ_CD", "STRATUM")) %>%
  dplyr::mutate(SAMA = as.numeric(SAMA),
                EFFTM1 = hms::parse_hm(EFFTM1),
                EFFTM0 = hms::parse_hm(EFFTM0),
                ITVTM0 = hms::parse_hm(ITVTM0),
                PERSONS_hik = as.numeric(PERSONS),
                ANGLERS_hik = as.numeric(ANGLERS),
                RODS_hik = as.numeric(RODS),
                EFFDUR = as.numeric(EFFDUR),
                EFFDUR = ifelse(is.na(EFFDUR), 0, EFFDUR),
                RODS_hik = ifelse(is.na(RODS_hik), 0, RODS_hik),
                PERSONS_hik = ifelse(is.na(PERSONS_hik), 0, PERSONS_hik),
                ANGLERS_hik = ifelse(is.na(ANGLERS_hik), 0, ANGLERS_hik),
                angler_hours = ANGLERS_hik*EFFDUR,    # number of anglers in interview * effort duration of interview
                rod_hours = RODS_hik*EFFDUR,         # number of rods in interview * effort duration of interview
                SSN = as.character(substr(STRATUM, 1, 2)),
                DTP = as.character(substr(STRATUM, 4, 4)), # daytype
                PRD = as.character(substr(STRATUM, 5, 5)), # period (AM vs PM)
                SPACE = as.character(substr(STRATUM, 7, 8)), # sectors
                MODE = as.character(substr(STRATUM, 10, 11))) %>%
  # daily sum of people and effort
  dplyr::left_join(., fn024, by=c("PRJ_CD", "SSN", "DTP", "PRD")) %>%
  dplyr::group_by(PRJ_CD, STRATUM, SAMA) %>%
  dplyr::summarize(
    SAMA=first(SAMA),
    STRATUM=first(STRATUM),
    SSN=first(SSN),
    DTP=first(DTP),
    PRD=first(PRD),
    PRD_DUR=first(PRD_DUR),
    ITVCNT_hi=sum(ifelse(is.na(ITVTM0), 0, 1)),
    ATYCNT_hi=first(ATYCNT),
    CHKCNT_hi = sum(CHKCNT),
    PF_hi = pf,#if (pf == "N") { 1 }  # If check counts were not done, PF=1 (always summer creels PF=1)
    #   else { ATYCNT_hi / CHKCNT_hi
    # },
    ANGLERS_hi=sum(ANGLERS_hik, na.rm=TRUE),
    PERSONS_hi=sum(PERSONS_hik, na.rm=TRUE),
    RODS_hi=sum(RODS_hik, na.rm=TRUE),
    EFFAO_hi=sum(angler_hours, na.rm=TRUE),
    EFFRO_hi=sum(rod_hours, na.rm=TRUE),
    EFFPO_hi=sum(EFFDUR, na.rm=TRUE)) %>%
  #daily mean of effort & activity
  dplyr::mutate(
    anglers.mean = ANGLERS_hi/ITVCNT_hi,
    rods.mean = RODS_hi/ITVCNT_hi,
    CIF_NN = dplyr::n(),
    #proportion of fishing activity
    PF_hi = ifelse(CHKFLAG == "1", ifelse(CHKCNT > 0, ITVCNT/CHKCNT, NA), 1),
    # Activity unit choice
    ATY2_hi = if (activity_unit == 2) {
      # Activity counted by group (boat, hut, etc.)
      ATYCNT_hi * PF_hi
    } else {
      # Activity unit = 1: counted by individual angler
      # ATY2 scaled by interviews per persons observed
      (ATYCNT_hi * CIF_NN / PERSONS_hi)*PF_hi
    },
    # Estimated Party Effort (EFFPE)--------------------------------------------
    EFFPE_hi = ATY2_hi*PRD_DUR,                                                   #total activity count per SAMA * period duration of SAMA
    # Estimated Angler Effort (EFFAE)-------------------------------------------
    EFFAE_hi = ifelse(ITVCNT_hi == 0, 0, EFFPE_hi*ANGLERS_hi/ITVCNT_hi),          #total angler effort per SAMA * mean # of anglers per SAMA
    # Estimated Rod Effort (EFFRE)----------------------------------------------
    EFFRE_hi = ifelse(ITVCNT_hi == 0, 0, EFFPE_hi*RODS_hi/ITVCNT_hi)) %>%         #total party effort per SAMA * mean # of rods per SAMA
  dplyr::ungroup() %>%
  dplyr::mutate(SSN = as.character(substr(STRATUM, 1, 2)), #used to be as.numeric()
                DTP = as.character(substr(STRATUM, 4, 4)), #used to be as.numeric()
                PRD = as.character(substr(STRATUM, 5, 5)), #used to be as.numeric()
                AREA = as.character(substr(STRATUM, 7, 8)),
                MODE = as.character(substr(STRATUM, 10, 11))) %>%
  dplyr::arrange(PRJ_CD, STRATUM, SAMA)

#calculate activity variance
ATY2_Var<-R_FR713_Daily %>%
  dplyr::group_by(PRJ_CD, STRATUM) %>%
  dplyr::summarise(ATY2_var_h = var(ATYCNT_hi, na.rm = TRUE) / n_distinct(na.omit(SAMA))) %>%
  tidyr::replace_na(., list(ATY2_var_h = 0))

#Return the datasets as a list
return(list(
  r_fr713_daily = R_FR713_Daily,
  ATY2_Var = ATY2_Var
))

}


