#' Two-stage roving creel effort and activity estimates (FR713)
#'
#' Performs two-stage estimation of angler effort (party-, angler-, and
#' rod-hours), activity counts, trip numbers, and associated standard errors
#' for a roving creel survey. Calculations proceed in three steps:
#' (1) daily estimates per SAMA, (2) stratum averages weighted by stratum
#' day counts, (3) summation to project-wide and subspace totals.
#'
#' @param clf A data frame: prepared creel log form (output of
#'   \code{prep_glis_columns()}).
#' @param fn121 A data frame: prepared interview header table.
#' @param fn024 A data frame: period definitions with PRD_DUR.
#' @param fn026 A data frame: subspace definitions.
#' @param fn028 A data frame: mode definitions.
#' @param stratdays A data frame: STRATDAYS table from \code{get_exceptdays_stratdays()}.
#' @param pf Character: Either "Y" or "N". Was a proportion of activity attributable to fishing recorded?
#'   Defaults to "N" (i.e. no) (appropriate for summer roving creels without check counts).
#' @param activity_unit Numeric. Denotes whether activity count unit provided is in groups (= 2) or individuals (= 1)
#' @return A named list with elements: \code{daily}, \code{stratum},
#'   \code{project}, \code{subspace}, \code{by_daytype}.
#' @export



calc_r_fr713_2stage <- function(clf, fn121, fn024, fn026, fn028, stratdays,
                               pf = "N", activity_unit = 2) {

  #--- Step 1: calculate daily means of anglers seen, interviewed, & effort ----

  step1 <- calc_r_fr713_2stage_step1(clf, fn121, fn024, fn026, fn028, pf)

  # --------------- Step 2: calculate stratum (h) estimates --------------------

  step2 <- calc_r_fr713_2stage_step2(fn026, fn024, fn028, stratdays, step1$r_fr713_daily, step1$ATY2_Var)

  # --------------- Step 3: Calculate Project-Wide Totals ----------------------

  step3 <- calc_r_fr713_2stage_step3(fn026, fn028, step2$r_fr713_stratum)

  # ------------- Return Datasets & Calculation Confirmation -------------------

print("FR713 for a two-stage roving creel has been calculated successfully.")

#Return the datasets as a list
return(list(R_FR713_ProjPartlake = step3$R_FR713_ProjPartlake,
              R_FR713_ProjSubspace = step3$R_FR713_ProjSubspace,
              R_FR713_ProjDayType = step3$R_FR713_ProjDayType,
              R_FR713_Daily = step1$r_fr713_daily,
              R_FR713_Stratum = step2$r_fr713_stratum,
              ATY2_Var = step1$ATY2_Var))
}




