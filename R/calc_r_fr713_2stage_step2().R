#' Two-stage roving creel effort and activity estimates (FR713)
#' The second step (2) stratum averages weighted by stratum day counts.

#R_FR713_Stratum 

#' @param ATY2_Var A data frame: variance of activity from \code{calc_r_fr713_2stage_step1()}
#' @param fn024 A data frame: period definitions with PRD_DUR.
#' @param fn026 A data frame: subspace definitions.
#' @param fn028 A data frame: mode definitions.
#' @param stratdays A data frame: STRATDAYS table from \code{get_exceptdays_stratdays()}.


calc_r_fr713_2stage_step2 <- function(fn026,fn024, fn028, stratdays, r_fr713_daily, ATY2_Var) { 
  
  # ----------------- calculate stratum (h) estimates --------------------------
  stratdays <- stratdays %>% mutate(DTP=as.character(DTP), 
                                    SSN=as.character(SSN), 
                                    PRJ_CD=as.character(PRJ_CD))
  
  # since not all strata might have been sampled----------------------------------
  # Expand STRATUM to all spatial units 
  stratdays_1v<-left_join(fn026, stratdays, by=c("PRJ_CD"))
  
  # Expand STRATUM to PERIODS used
  stratdays_1v<-left_join(fn024, stratdays_1v, by=c("PRJ_CD", "SSN", "DTP"))
  
  # Expand STRATUM to MODE used
  stratdays_1v<-left_join(fn028, stratdays_1v, by=c("PRJ_CD"))
  #-------------------------------------------------------------------------------
  
  
  
  R_FR713_Stratum_1 <- r_fr713_daily %>% 
    dplyr::left_join(stratdays_1v, .,  by=c("SSN", "DTP", "PRJ_CD",  "AREA", "PRD", "PRD_DUR", "MODE")) # %>% #by=c("SSN", "DTP", "PRJ_CD", "SPACE"="AREA", "PRD", "PRD_DUR", "MODE") #no longer need to change AREA to = SPACE
  
  R_FR713_Stratum <-  R_FR713_Stratum_1 %>% 
    dplyr::mutate(STRAT_HRS_h = PRD_DUR*STRAT_DAYS, 
                  STRATUM = paste0(SSN, "_", DTP, PRD, "_", AREA, "_", MODE)) %>% 
                  #STRATUM = paste0("0", SSN, "_", DTP, PRD, "_", AREA, "_0", MODE)) %>% #changed SPACE to AREA
    dplyr::group_by(PRJ_CD, STRATUM) %>%
    dplyr::summarize(
      STRAT_DAYS_s = first(STRAT_DAYS),
      PRD_DUR = first(PRD_DUR), # length of period (hours)
      SAM_DAYS_h = length(unique(SAMA)), # number of sample days --> still this if multiple SAMAs per day? (1 per sector per day)
      ATYCNT_h = sum(ATYCNT_hi, na.rm=TRUE), # total activity (sum)
      ATY_NN_h =  sum(ifelse(is.na(ATYCNT_hi), 0, 1)), # number of activity counts 
      ITVCNT_h = sum(ITVCNT_hi, na.rm=TRUE), # total interviews (sum)
      PERSONS_h = sum(PERSONS_hi, na.rm=TRUE),
      ANGLERS_h = sum(ANGLERS_hi, na.rm=TRUE),
      RODS_h = sum(RODS_hi, na.rm=TRUE),
      trip_a = sum(EFFAE_hi), 
      ATY2_h = mean(ATY2_hi),
      EFFPE_h = mean(EFFPE_hi)*STRAT_DAYS_s,
      EFFAO_h = sum(EFFAO_hi, na.rm=TRUE),
      EFFAE_h = mean(EFFAE_hi)*STRAT_DAYS_s,
      EFFRO_h = sum(EFFRO_hi, na.rm=TRUE),
      EFFRE_h = mean(EFFRE_hi)*STRAT_DAYS_s,
      ATY2_sum = sum(ATY2_hi, na.rm=TRUE),
      EFFPE_VR_h = STRAT_DAYS_s^2*(var(EFFPE_hi)/n_distinct(SAMA)),
      EFFAE_VR_h = STRAT_DAYS_s^2*(var(EFFAE_hi)/n_distinct(SAMA)),
      EFFRE_VR_h = STRAT_DAYS_s^2*(var(EFFRE_hi)/n_distinct(SAMA))
    ) %>% 
    dplyr::mutate(
      STRAT_HRS_h = STRAT_DAYS_s*PRD_DUR,
      ANGLERS_MN_h = ANGLERS_h/ITVCNT_h,
      RODS_MNA_h = RODS_h/ITVCNT_h,
      TRIPNE_h = ifelse(EFFAE_h>0, trip_a*ITVCNT_h/(2*EFFAO_h), NA),
      EFFPE_SE_h = sqrt(EFFPE_VR_h),
      EFFAE_SE_h = sqrt(EFFAE_VR_h),
      EFFRE_SE_h = sqrt(EFFRE_VR_h),
      SSN = as.character(substr(STRATUM, 1, 2)), 
      DTP = as.character(substr(STRATUM, 4, 4)),
      PRD = as.character(substr(STRATUM, 5, 5)),
      AREA = as.character(substr(STRATUM, 7, 8)),
      MODE = as.character(substr(STRATUM, 10, 11))
    ) %>% 
    dplyr::left_join(., ATY2_Var, by = c("PRJ_CD", "STRATUM")) %>% 
    dplyr::group_by(PRJ_CD, AREA) %>% 
    dplyr::mutate(p_Strata = STRAT_HRS_h/sum(STRAT_HRS_h, na.rm = TRUE), 
                  weighted.ATY2_h = ATY2_h*p_Strata, 
                  ATY2_VR_h = (p_Strata^2)*ATY2_var_h)
  
  
  #Return the dataset as a list 
  return(list(
    r_fr713_stratum = R_FR713_Stratum
  )) 
  
}

  