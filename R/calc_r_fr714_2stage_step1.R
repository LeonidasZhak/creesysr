#' Two-stage roving creel species catch and effort estimates (total & targeted) (FR714)
#'
#' The first step:  (1) daily estimates per SAMA
#'
#' @param clf A data frame: prepared creel log form (output of \code{prep_CLF()}).
#' @param fn121 A data frame: prepared interview header table.
#' @param fn123 A data frame: catch breakdown per species (+ per targeted)
#' @param r_fr713_daily A data frame: R_FR713_DAILY table from \code{calc_r_fr713_2stage()}.
#' @param r_fr713_stratum A data frame: R_FR713_STRATUM table from \code{calc_r_fr713_2stage()}.
#' @return A named list with elements: \code{daily}, \code{stratum},
#'   \code{project}, \code{subspace}.
#' @export


calc_r_fr714_2stage_step1 <- function(clf, fn121, fn123, r_fr713_daily) {


  #------- calculate daily means of total and targetted effort, catch, harvest per spc --------
  # the prefix R_ indicates "roving"

  R_FR714 <- left_join(clf, fn121, by = c("YEAR", "PRJ_CD", "STRATUM", "SAMA", "AREA", "MODE", "DATE")) %>%
    mutate(ATYCNT=as.numeric(ATYCNT),
           ATYCNT=ifelse(is.na(ATYCNT), 0, ATYCNT), # there should be no NA values (VICTORIA NB check this in the data)
           ITVCNT=as.numeric(ITVCNT),
           ITVCNT=ifelse(is.na(ITVCNT), 0, ITVCNT)) %>%
    dplyr::select(-YEAR) %>%
    left_join(., fn123, by=c("PRJ_CD", "SAM")) %>%
    mutate(
      SAMA=as.numeric(SAMA), # unique identifier for each day+area
      EFFTM1=parse_hm(EFFTM1), # fishing end time
      EFFTM0=parse_hm(EFFTM0), # fishing start time
      ITVTM0= parse_hm(ITVTM0), # interview time

      HVSCNT=as.numeric(HVSCNT),
      HVSCNT=ifelse(is.na(HVSCNT), 0, HVSCNT),

      RLSCNT=as.numeric(RLSCNT),
      RLSCNT=ifelse(is.na(RLSCNT), 0, RLSCNT),

      # recalculate catch since Survey123 did not populate the catch field correctly and in FN2 some NA are present in fields if not entered properly
      CATCNT=(as.numeric(HVSCNT)+as.numeric(RLSCNT)),

      ANGLERS=as.numeric(ANGLERS),
      PERSONS=as.numeric(PERSONS),
      RODS=as.numeric(RODS),

      EFFDUR=ifelse(is.na(EFFDUR), 0, EFFDUR),

      # likely not required for GLIS data since this pre-processing would be done before upload
      EFFDUR=ifelse(EFFCMP==1, difftime(EFFTM1, EFFTM0, units="hours"), difftime(ITVTM0, EFFTM0, units="hours")),

      # some interviews had a group take a long break and these breaks are not subtracted from the effort duration
      # for testing:
      #Break = replace_na(Break, 0),
      #Break.Duration = replace_na(Break.Duration, 0),
      #Break_time=Break.Duration,
      #EFFDUR=ifelse(Break==1, (EFFDUR-Break_time), EFFDUR),

      EFFDUR=ifelse(EFFDUR<0, 0, EFFDUR),
      EFFDUR=round(as.numeric(EFFDUR), 4), #FN2 already had a EFFDUR and some were EFFDURC =2 so the time was added in manually in FN2 and not calculated


      # *01 (suffix) means targeted
      EFFAO1_hik=ifelse(SEK==1, (EFFDUR*ANGLERS), 0), # SOUGHT (YES = 1), assigned 0 if the species was not sought
      EFFRO1_hik=ifelse(SEK==1, (EFFDUR*RODS), 0),
      EFFPO1_hik=ifelse(SEK==1, (EFFDUR*1), 0),

      EFFAO_hik=round(EFFDUR*ANGLERS, 4), # non-target/all angler effort
      EFFRO_hik=round(EFFDUR*RODS, 4), # non-target/all rod effort
      EFFPO_hik=round(EFFDUR, 0), # non-target/all party effort

      CATNO_hik= (HVSCNT+RLSCNT), # CATNO_hik # number of fish caught by a party
      HVSNO_hik= HVSCNT, # HVSNO_hik # number of fish harvested

      CATNO1_hik=ifelse(SEK==1, (HVSCNT+RLSCNT), 0),
      HVSNO1_hik=ifelse(SEK==1, (HVSCNT), 0)) %>%


    group_by(PRJ_CD, STRATUM, SAMA , SPC) %>%
    dplyr::summarize(

      CATNO_hi=sum(CATNO_hik, na.rm=TRUE), # all catch (target + plus non targeted)
      HVSNO_hi=sum(HVSNO_hik, na.rm=TRUE), # all harvest(target + plus non targeted)

      CATNO1_hi=sum(CATNO1_hik, na.rm=TRUE), # targeted catch (target)
      HVSNO1_hi=sum(HVSNO1_hik, na.rm=TRUE), # targeted harvest (target)

      EFFAO1_hi=sum(EFFAO1_hik, na.rm=TRUE), # targeted angler hours
      EFFRO1_hi=sum(EFFRO1_hik, na.rm=TRUE), # targeted rod hours
      EFFPO1_hi=sum(EFFPO1_hik, na.rm=TRUE)  # targeted party hours as base unit

    ) %>% # next step is the 2-stage estimation process (daily > stratum)
    left_join (r_fr713_daily, ., by=c("PRJ_CD", "STRATUM", "SAMA")) %>% # join with the daily effort estimates

    mutate(EFFAE1_hi=ifelse(EFFAO_hi==0, 0, (EFFAE_hi*EFFAO1_hi/EFFAO_hi)), # angler effort (sought) total times fraction targeted
           EFFRE1_hi=ifelse(EFFRO_hi==0, 0, (EFFRE_hi*EFFRO1_hi/EFFRO_hi)), # rod effort (sought) total times fraction targeted
           EFFPE1_hi=ifelse(EFFPO_hi==0, 0, (EFFPE_hi*EFFPO1_hi/EFFPO_hi)),

           # CATNE # stratum (h) sample day (i) estimates of number caught are calculated as a product of effort * CUE
           # this estimate can be in rod-hours, angler-hours or party-hours as the base effort unit
           # the original CREESYS used rod-hours (FR71 Unit in RUN = 2)

           # Before making any comparisons with historic estimates - need to check the project definition file to see what the FR71_Unit is in FN2:
           # > CATNE_hi = EFFRE_hi * (CATNO_hi/EFFRO_hi) # ROD-HOURS AS BASE UNIT
           # FR71_UNIT ='0' rod-hours

           # > CATNE_hi = EFFAE_hi * (CATNO_hi/EFFAO_hi) # ANGLER-HOURS AS BASE UNIT
           # FR71_UNIT = '1' angler-hours

           # > CATNE_hi = EFFPE_hi * (CATNO_hi/EFFDUR_hi) # party-HOURS AS BASE UNIT
           # FR71_UNIT = '2' party-hours as the base unit

           #**  Effort (EFFPO_hi & EFFPE_hi) units for catch & harvest can be changed below to reflect project needs: e.g. from party hrs (EFFPO_hi & EFFPE_hi) to angler hrs (EFFAO_hi & EFFAE_hi), etc. --> Need to ensure consistency across calculations if changes are made **##

           CATNE_hi=ifelse(EFFPO_hi  == 0, 0, (EFFPE_hi  * CATNO_hi  / EFFPO_hi)),
           CATNE_hi=round(CATNE_hi, 1),

           CATNE1_hi=ifelse(EFFPO1_hi == 0, 0, (EFFPE1_hi * CATNO1_hi / EFFPO1_hi)),
           CATNE1_hi= round(CATNE1_hi, 1),


           # REPEAT FOR HARVEST -------------------------------------------------------

           # > HVSNE # daily estimates of number harvested are calculated as a product of effort * HUE
           # this estimate can be in rod-hours, angler-hours or party-hours as the base effort unit
           # CREESYS used rod-hours

           # > HVSNE_hi = EFFRE_hi * (sum(HVSNO_hik)/ sum(EFFRO_hik)) # ROD-HOURS AS BASE UNIT
           # FR71_UNIT ='0' rod-hours

           # > HVSNE_hi = EFFAE_hi * (sum(HVSNO_hik)/ sum(EFFAO_hik)) # ANGLER-HOURS AS BASE UNIT
           # FR71_UNIT = '1' angler-hours

           # > HVSNE_hi = EFFPE_hi * (sum(HVSNO_hik)/ sum(EFFDUR_hik)) # ANGLER-HOURS AS BASE UNIT

           HVSNE_hi= ifelse(EFFPO_hi  == 0, 0, (EFFPE_hi  * HVSNO_hi  / EFFPO_hi)),
           HVSNE_hi= round(HVSNE_hi, 0),
           HVSNE1_hi= ifelse(EFFPO1_hi == 0, 0, (EFFPE1_hi * HVSNO1_hi / EFFPO1_hi)),
           HVSNE1_hi= round(HVSNE1_hi, 0)) %>% filter(!is.na(SPC))
  ## Rounded HARVEST to a whole number


  #return dataframe
  return(R_FR714)

}
