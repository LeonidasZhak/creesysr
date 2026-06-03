#' Two-stage roving creel species catch and effort estimates (total & targeted) (FR714)
#'
#' The second step: (2) stratum averages weighted by stratum
#'
#' @param clf A data frame: prepared creel log form (output of \code{prep_CLF()}).
#' @param fn121 A data frame: prepared interview header table.
#' @param fn123 A data frame: catch breakdown per species (+ per targeted)
#' @param r_fr713_daily A data frame: R_FR713_DAILY table from \code{calc_r_fr713_2stage()}.
#' @param r_fr713_stratum A data frame: R_FR713_STRATUM table from \code{calc_r_fr713_2stage()}.
#' @return A named list with elements: \code{daily}, \code{stratum},
#'   \code{project}, \code{subspace}.
#' @export


calc_r_fr714_2stage_step2 <- function(r_fr714, r_fr713_stratum) {


# R_FR714 Stratum Averages needed for the variance calculations

R_FR714_Avgsa <- r_fr714 %>%
  group_by(PRJ_CD, STRATUM, SPC) %>%
  dplyr::summarize(
    EFFRE1_MN_ha = sum(EFFRE1_hi),
    EFFAE1_MN_ha = sum(EFFAE1_hi),
    HVSNE_MN_ha= sum(HVSNE_hi),
    CATNE_MN_ha= sum(CATNE_hi))

R_FR714_Avgs<- left_join(R_FR714_Avgsa, r_fr713_stratum, by=c("PRJ_CD", "STRATUM")) %>%
  mutate(EFFRE1_MN_h = EFFRE1_MN_ha/SAM_DAYS_h,
         EFFAE1_MN_h = EFFAE1_MN_ha/SAM_DAYS_h,
         HVSNE_MN_h= HVSNE_MN_ha/SAM_DAYS_h,
         CATNE_MN_h= CATNE_MN_ha/SAM_DAYS_h)

R_FR714_Avgs<-R_FR714_Avgs %>%
  dplyr::select(PRJ_CD,
                STRATUM,
                SPC,
                SAM_DAYS_h,
                EFFRE1_MN_h,
                EFFAE1_MN_h,
                HVSNE_MN_h,
                CATNE_MN_h)

# R_FR714 Stratum calculations--------------------------------------------------

R_FR713_Stratum_a<-r_fr713_stratum %>% # just take bare minimum columns from FR713
  dplyr::select(PRJ_CD,
                STRATUM,
                STRAT_DAYS_s,
                EFFAO_h,
                EFFAE_h,
                EFFRO_h,
                EFFRE_h)

R_FR714_Stratum<-left_join(R_FR713_Stratum_a, r_fr714, by=c("PRJ_CD", "STRATUM")) %>%
  left_join(., R_FR714_Avgs, by=c("PRJ_CD", "STRATUM", "SPC")) %>%
  group_by(PRJ_CD, STRATUM, SPC) %>%
  dplyr::summarize(
    SAM_DAYS_h=first(SAM_DAYS_h),
    STRAT_DAYS=first(STRAT_DAYS_s),
    EFFAO_h=first(EFFAO_h),
    EFFAE_h=first(EFFAE_h),
    EFFRO_h=first(EFFRO_h),
    EFFRE_h=first(EFFRE_h),

    HVSNE_MN_h=first(HVSNE_MN_h),
    HVSNO_h=sum(HVSNO_hi, na.rm=TRUE),
    HVSNE_ha= sum(HVSNE_hi, na.rm=TRUE),

    CATNO_h=sum(CATNO_hi, na.rm=TRUE),
    CATNE_ha= sum(CATNE_hi, na.rm=TRUE),

    CATNO1_h= sum(CATNO1_hi, na.rm=TRUE),
    CATNE1_ha= sum(CATNE1_hi, na.rm=TRUE),

    # Variance----------------------------------------------------------------------
    HVSNE_VR_h= ifelse(SAM_DAYS_h<2, NA, (STRAT_DAYS^2))*(sum((HVSNE_hi-HVSNE_MN_h)^2)+(SAM_DAYS_h-n())*first(HVSNE_MN_h^2))/(SAM_DAYS_h-1)/SAM_DAYS_h,

    CATNE_VR_h= ifelse(SAM_DAYS_h<2, NA, (STRAT_DAYS^2))*(sum((CATNE_hi-CATNE_MN_h)^2)+(SAM_DAYS_h-n())*first(CATNE_MN_h^2))/(SAM_DAYS_h-1)/SAM_DAYS_h,

    #-------------------------------------------------------------------------------

    EFFAO1_h= sum(EFFAO1_hi, na.rm=TRUE),
    EFFAE1_ha= sum(EFFAE1_hi, na.rm=TRUE),  #(sum(EFFAE1_hi)/SAM_DAYS_h*STRAT_DAYS),

    EFFRO1_h= sum(EFFRO1_hi, na.rm=TRUE),
    EFFRE1_ha= sum(EFFRE1_hi, na.rm=TRUE), #(sum(EFFRE1_hi)/SAM_DAYS_h*STRAT_DAYS) ,

    # Variance -----------------------------------------------------------------
    EFFRE1_VR_h=ifelse(SAM_DAYS_h<2, NA, (STRAT_DAYS^2))*(sum((EFFRE1_hi-EFFRE1_MN_h)^2)+(SAM_DAYS_h-n())*first(EFFRE1_MN_h^2))/(SAM_DAYS_h-1)/SAM_DAYS_h

  ) %>%
  mutate(
    CATNE_h= round(CATNE_ha/SAM_DAYS_h*STRAT_DAYS, 0),
    HVSNE_h= round(HVSNE_ha/SAM_DAYS_h*STRAT_DAYS, 0),
    CATNE1_h= round(CATNE1_ha/SAM_DAYS_h*STRAT_DAYS, 0),

    CATNE1_PC_h= ifelse(CATNE_h>0, ((CATNE1_h/CATNE_h)*100), NA),

    HVSCAT_PC_h= ifelse(CATNE_h>0, ((HVSNE_h/CATNE_h)*100), NA) ,

    EFFAE1_h= round(EFFAE1_ha/SAM_DAYS_h*STRAT_DAYS, 0),
    EFFRE1_h= round(EFFRE1_ha/SAM_DAYS_h*STRAT_DAYS, 0),

    EFFRE1_PC_h=round((EFFRE1_h/EFFRE_h*100), digits=0),
    CUENAO_h= (CATNO_h/EFFRO_h),
    CUENAO1_h= ifelse(EFFRO1_h>0, CATNO1_h/EFFRO1_h, 0),

    CUENAE_h= CATNE_h/EFFRE_h,
    CUENAE1_h=  ifelse(EFFRE1_h>0, CATNE1_h/EFFRE1_h, 0),

    SSN = substr(STRATUM, 1, 2),
    DTP = substr(STRATUM, 4, 4),
    PRD = substr(STRATUM, 5, 5),
    SPACE = substr(STRATUM, 7, 8),
    MODE = substr(STRATUM, 10, 11)
  )

return(R_FR714_Stratum)

}
