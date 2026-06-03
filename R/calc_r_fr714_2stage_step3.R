#' Two-stage roving creel species catch and effort estimates (total & targeted) (FR714)
#'
#' The third step: (3) summation to project-wide and subspace totals.
#'
#' @param fn012 A data frame: planned sampling methodology of species caught by anglers
#' @param r_fr713_stratum A data frame: R_FR713_STRATUM table from \code{calc_r_fr713_2stage()}.
#' @param r_fr713_ProjPartlake description
#' @return A named list with elements: \code{daily}, \code{stratum},
#'   \code{project}, \code{subspace}.
#' @export


calc_r_fr714_2stage_step3 <- function(fn012, r_fr714_Stratum, r_fr713_ProjPartlake) {

  # R_FR714 Summations --------------------------------------------------

  R_FR714_ProjPart <- r_fr714_Stratum %>%
    group_by(PRJ_CD, SPC) %>%
    dplyr::summarise(
      EFFRO1=sum(EFFRO1_h, na.rm=TRUE), # observed targeted effort as rod-hours
      EFFAE1=sum(EFFAE1_h, na.rm=TRUE), # estimated targeted effort as angler-hours
      EFFRE1=sum(EFFRE1_h, na.rm=TRUE), # estimated targeted effort as rod-hours
      HVSNO = sum(HVSNO_h, na.rm = T), # observed harvest
      HVSNE = sum(HVSNE_h, na.rm=TRUE), # estimated harvest (sum)
      EFFRE1_VR=sum(EFFRE1_VR_h, na.rm=TRUE),  # Effort variance
      HVSNE_VR = sum(HVSNE_VR_h, na.rm=TRUE),    # Harvest variance
      CATNO=sum(CATNO_h, na.rm=TRUE), # observed catch
      CATNE=sum(CATNE_h, na.rm=TRUE), # estimated catch
      CATNE_VR = sum(CATNE_VR_h, na.rm=TRUE), # Catch variance
      CATNO1=sum(CATNO1_h, na.rm=TRUE), # observed targeted catch
      CATNE1=sum(CATNE1_h, na.rm=TRUE) # estimated targeted catch
    ) %>%

    mutate(
      EFFRE1_SE_Percent=ifelse(EFFRE1>0, round(((EFFRE1_VR)^0.5)/EFFRE1*100, digits=0), NA),
      HVSNE_SE_Percent=ifelse(HVSNE>0, round(((HVSNE_VR)^0.5)/HVSNE*100, digits=0), NA), # Percent RSE for harvest estimate
      HVSNE_95=format(round(HVSNE*HVSNE_SE_Percent/100*1.96, digits=0),big.mark = ",", trim=TRUE),
      CATNE_SE_Percent=ifelse(CATNE>0, round(((CATNE_VR)^0.5)/CATNE*100, digits=0), NA),  # Percent RSE for catch estimate
      EFFRE1_SE_Percent=ifelse(EFFRE1>0, round(((EFFRE1_VR)^0.5)/EFFRE1*100, digits=0), NA),
      CATNE1_PC=ifelse(CATNE>0, round((CATNE1/CATNE)*100, digits=0), NA), # Percent (%) of catch that was from targeted effort
      HVSCAT_PC=ifelse(CATNE1>0, round((HVSNE/CATNE)*100, digits=0), NA) # Percent (%) of the targeted catch that was kept
    ) %>%

    left_join(., r_fr713_ProjPartlake, by=c("PRJ_CD")) %>%

    mutate(
      EFFRE1_PC=round((EFFRE1/EFFRE)*100, digits=0), # Percent (%) Targeted (Target/total) effort
      CUENAO=CATNO/EFFRO, # observed CUE all (rod-hours base effort)
      CUENAO1=ifelse(EFFRO1>0, CATNO1/EFFRO1, NA), # observed CUE targeted (rod-hours base effort)
      CUENAE=CATNE/EFFRE, # estimates CUE all
      CUENAE1=ifelse(EFFRE1>0, CATNE1/EFFRE1, NA), # targeted CUE targeted
      HUENAE = HVSNE / EFFRE, #estimated HUE all
      EFFRE1_95 = (round((EFFRE1*EFFRE1_SE_Percent/100*1.96), digits=0)),
      CATNE_95 = (round((CATNE*CATNE_SE_Percent/100*1.96), digits=0)),

      EFFRE1k = (round(as.numeric(EFFRE1), -3) / 1000),
      EFFRE1_95k = (round((EFFRE1*EFFRE1_SE_Percent/100*1.96), -3) / 1000),
      CATNE_95k = (round((CATNE*CATNE_SE_Percent/100*1.96), -3) / 1000),
      CATNEk = (round(as.numeric(CATNE), -3) / 1000),

      HVSNE_95k = (round((HVSNE*HVSNE_SE_Percent/100*1.96), -3) / 1000),
      HVSNEk = (round(as.numeric(HVSNE), -3) / 1000),

      EFFRE1k= as.character(paste0(EFFRE1k, "K")),
      EFFRE1_95k= as.character(paste0(EFFRE1_95k, "K")),
      CATNEk= as.character(paste0(CATNEk, "K")),
      CATNE_95k= as.character(paste0(CATNE_95k, "K")),
      HVSNEk= as.character(paste0(HVSNEk, "K")),
      HVSNE_95k= as.character(paste0(HVSNE_95k, "K"))
    ) %>% ungroup()

  return(R_FR714_ProjPart)

}

