#' Two-stage roving creel species catch and effort estimates (total & targeted) (FR714)
#'
#' Calculations proceed in three steps:
#' (1) daily estimates per SAMA, (2) stratum averages weighted by stratum
#' day counts, (3) summation to project-wide and subspace totals.
#'
#' @param clf A data frame: prepared creel log form (output of \code{prep_CLF()}).
#' @param fn121 A data frame: prepared interview header table.
#' @param fn123 A data frame: catch breakdown per species (+ per targeted)
#' @param fn012 a data frame: planned sampling methodology of species caught by anglers
#' @param r_fr713_daily A data frame: R_FR713_DAILY table from \code{calc_r_fr713_2stage()}.
#' @param r_fr713_stratum A data frame: R_FR713_STRATUM table from \code{calc_r_fr713_2stage()}.
#' @param r_fr713_projpartlake a data frame: R_FR713_projpartlake table from \code{calc_r_fr713_2stage()}
#' @return A named list with elements: \code{daily}, \code{stratum},
#'   \code{project}, \code{subspace}.
#' @export

calc_r_fr714_2stage <- function(clf, fn121, fn123, fn012, r_fr713_daily, r_fr713_stratum,
                                     r_fr713_projpartlake) {

  #--- Step 1: calculate daily means of total & targeted catch & harvest for each spc ----

  step1 <- calc_r_fr714_2stage_step1(clf, fn121, fn123, r_fr713_daily)

  # --------------- Step 2: calculate stratum (h) estimates --------------------

  step2 <- calc_r_fr714_2stage_step2(step1, r_fr713_stratum)

  # --------------- Step 3: Calculate Project-Wide Totals ----------------------

  step3 <- calc_r_fr714_2stage_step3(fn012, step2, r_fr713_projpartlake)

  # ------------- Return Datasets & Calculation Confirmation -------------------

  print("FR714 for a two-stage roving creel has been calculated successfully.")

  #Return the datasets as a list
  return(list(R_FR714_ProjPart = step3,
              R_FR714_Stratum = step2,
              R_FR714 = step1
              ))

}
