#' Two-stage roving creel effort and activity estimates (FR713)
#' The third step (3) summation to project-wide and subspace totals.

#R_FR713_ProjPartlake, R_FR713_ProjSubspace, R_FR713_ProjDayType. 

#' @param fn026 A data frame: subspace definitions.
#' @param fn028 A data frame: mode definitions.
#' @param R_FR713_Stratum A data frame: R_FR713_Stratum table from \code{calc_r_fr713_2stage_step2()}.


calc_r_fr713_2stage_step3 <- function(fn026, fn028, r_fr713_stratum) { 
  
  # ------------------ Calculate Project-Wide Totals --------------------------
  
  cspace<-nrow(fn026)
  cmode<-nrow(fn028)
  
  R_FR713_ProjPartlake<-as.data.frame(r_fr713_stratum)%>% 
    dplyr::group_by(PRJ_CD) %>% 
    dplyr::summarise(SAM_DAYS=sum(SAM_DAYS_h, na.rm=TRUE), 
                     STRAT_HRS=sum(as.numeric(STRAT_HRS_h))/cspace/cmode,
                     ATY_NN=sum(ATY_NN_h, na.rm=TRUE),
                     ATYCNT=sum(ATYCNT_h, na.rm=TRUE), 
                     ITVCNT=sum(ITVCNT_h, na.rm=TRUE), 
                     PERSONS=sum(PERSONS_h, na.rm=TRUE), 
                     ANGLERS=sum(ANGLERS_h, na.rm=TRUE),
                     RODS=sum(RODS_h, na.rm=TRUE), 
                     
                     ATY2_v=sum(weighted.ATY2_h, na.rm = TRUE),
                     
                     TRIPNE=sum(TRIPNE_h, na.rm=TRUE),
                     EFFPE=sum(EFFPE_h, na.rm=TRUE), 
                     EFFAO=sum(EFFAO_h, na.rm=TRUE), 
                     EFFAE=sum(EFFAE_h, na.rm=TRUE), 
                     EFFRO=sum(EFFRO_h, na.rm=TRUE), 
                     
                     EFFRE=sum(EFFRE_h, na.rm=TRUE), 
                     EFFPE_VR=sum(EFFPE_VR_h, na.rm=TRUE), 
                     EFFAE_VR=sum(EFFAE_VR_h, na.rm=TRUE), 
                     EFFRE_VR=sum(EFFRE_VR_h, na.rm=TRUE),
                     ATY2_VR=sum(ATY2_VR_h, na.rm=TRUE)) %>% 
    
    dplyr::mutate(
      ANGLERS_MN=ANGLERS/ITVCNT,
      RODS_MN=RODS/ANGLERS,
      ATY2=ATY2_v,
      EFFPE_SE=sqrt(EFFPE_VR),
      EFFAE_SE=sqrt(EFFAE_VR), 
      EFFRE_SE=sqrt(EFFRE_VR), 
      EFFRE_SE_percent=EFFRE_SE/EFFRE*100,
      EFFAE_SE_percent=EFFAE_SE/EFFAE*100,
      ATY2_SE=sqrt(ATY2_VR),
      ATY2_SE_percent=ATY2_SE/ATY2*100)
  
  
  # ------------------ Calculate Subspace Totals --------------------------
  
  R_FR713_ProjSubspace <- as.data.frame(r_fr713_stratum)%>% 
    dplyr::group_by(AREA) %>% 
    dplyr::summarise(SAM_DAYS = sum(SAM_DAYS_h, na.rm=TRUE), 
                     STRAT_HRS = sum(as.numeric(STRAT_HRS_h))/cspace/cmode,
                     ATY_NN = sum(ATY_NN_h, na.rm=TRUE),
                     ATYCNT = sum(ATYCNT_h, na.rm=TRUE), 
                     ITVCNT = sum(ITVCNT_h, na.rm=TRUE), 
                     PERSONS = sum(PERSONS_h, na.rm=TRUE), 
                     ANGLERS = sum(ANGLERS_h, na.rm=TRUE),
                     RODS = sum(RODS_h, na.rm=TRUE), 
                     
                     ATY2_v = sum(weighted.ATY2_h, na.rm = TRUE),
                     
                     TRIPNE = sum(TRIPNE_h, na.rm=TRUE),
                     EFFPE = sum(EFFPE_h, na.rm=TRUE), 
                     EFFAO = sum(EFFAO_h, na.rm=TRUE), 
                     EFFAE = sum(EFFAE_h, na.rm=TRUE), 
                     EFFRO = sum(EFFRO_h, na.rm=TRUE), 
                     
                     EFFRE = sum(EFFRE_h, na.rm=TRUE), 
                     EFFPE_VR = sum(EFFPE_VR_h, na.rm=TRUE), 
                     EFFAE_VR = sum(EFFAE_VR_h, na.rm=TRUE), 
                     EFFRE_VR = sum(EFFRE_VR_h, na.rm=TRUE),
                     ATY2_VR = sum(ATY2_VR_h, na.rm=TRUE)) %>% 
    
    dplyr::mutate(
      ANGLERS_MN = ANGLERS/ITVCNT,
      RODS_MN = RODS/ANGLERS,
      ATY2 = ATY2_v,
      EFFPE_SE = sqrt(EFFPE_VR),
      EFFAE_SE = sqrt(EFFAE_VR), 
      EFFRE_SE = sqrt(EFFRE_VR), 
      EFFRE_SE_percent = EFFRE_SE/EFFRE*100,
      EFFAE_SE_percent = EFFAE_SE/EFFAE*100,
      ATY2_SE = sqrt(ATY2_VR),
      ATY2_SE_percent = ATY2_SE/ATY2*100)
  
  
  
  # ------------------ Calculate Daytype by Subspace Totals ----------------------
  
  R_FR713_ProjDayType <- as.data.frame(r_fr713_stratum)%>% 
    dplyr::group_by(DTP,AREA) %>% 
    dplyr::summarise(SAM_DAYS = sum(SAM_DAYS_h, na.rm=TRUE), 
                     STRAT_HRS = sum(as.numeric(STRAT_HRS_h))/cspace/cmode,
                     ATY_NN = sum(ATY_NN_h, na.rm=TRUE),
                     ATYCNT = sum(ATYCNT_h, na.rm=TRUE), 
                     ITVCNT = sum(ITVCNT_h, na.rm=TRUE), 
                     PERSONS = sum(PERSONS_h, na.rm=TRUE), 
                     ANGLERS = sum(ANGLERS_h, na.rm=TRUE),
                     RODS = sum(RODS_h, na.rm=TRUE), 
                     
                     ATY2_v = sum(weighted.ATY2_h, na.rm = TRUE),
                     
                     TRIPNE = sum(TRIPNE_h, na.rm=TRUE),
                     EFFPE = sum(EFFPE_h, na.rm=TRUE), 
                     EFFAO = sum(EFFAO_h, na.rm=TRUE), 
                     EFFAE = sum(EFFAE_h, na.rm=TRUE), 
                     EFFRO = sum(EFFRO_h, na.rm=TRUE), 
                     
                     EFFRE = sum(EFFRE_h, na.rm=TRUE), 
                     EFFPE_VR = sum(EFFPE_VR_h, na.rm=TRUE), 
                     EFFAE_VR = sum(EFFAE_VR_h, na.rm=TRUE), 
                     EFFRE_VR = sum(EFFRE_VR_h, na.rm=TRUE),
                     ATY2_VR = sum(ATY2_VR_h, na.rm=TRUE)) %>% 
    
    dplyr::mutate(
      ANGLERS_MN = ANGLERS/ITVCNT,
      RODS_MN = RODS/ANGLERS,
      ATY2 = ATY2_v,
      EFFPE_SE = sqrt(EFFPE_VR),
      EFFAE_SE = sqrt(EFFAE_VR), 
      EFFRE_SE = sqrt(EFFRE_VR), 
      EFFRE_SE_percent = EFFRE_SE/EFFRE*100,
      EFFAE_SE_percent = EFFAE_SE/EFFAE*100,
      ATY2_SE = sqrt(ATY2_VR),
      ATY2_SE_percent = ATY2_SE/ATY2*100)
  
  #Return the datasets as a list
  return(list(
    R_FR713_ProjPartlake = R_FR713_ProjPartlake,
    R_FR713_ProjSubspace = R_FR713_ProjSubspace,
    R_FR713_ProjDayType  = R_FR713_ProjDayType
  ))
  
}
