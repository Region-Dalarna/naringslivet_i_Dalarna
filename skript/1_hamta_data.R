# Skript som hämtar data och skapar figurer/variabler som används för att skapa markdown-rapporten. ctrl+A följt av ctrl+enter för att köra skriptet

#Det finns två alternativ för skriptet:

# 1: Kör skriptet utan att uppdatera data - sätt variabeln uppdatera_data till FALSE. Då läses den senast sparade versionen av R-studio global environment in.
# Detta är ett bra alternativ om man enbart vill ändra text eller liknande, men inte uppdatera data.

# 2: Uppdatera data - sätt variabeln uppdatera_data till TRUE. Då uppdateras data, alla figurer skapas på nytt och en ny enviroment sparas.
# Tar längre tid (ett par minuter) och medför en risk att text inte längre är aktuell då figurer har uppdaterats med nya data.

hoppa_over_felhantering = FALSE

uppdatera_data = TRUE
spara_figurer = FALSE

if (!requireNamespace("rddiagram", quietly = TRUE)) {
  remotes::install_github("Region-Dalarna/rdpaket", subdir = "packages/rddiagram")
}

if (!requireNamespace("rdverktyg", quietly = TRUE)) {
  remotes::install_github("Region-Dalarna/rdpaket", subdir = "packages/rdverktyg")
}

if (!requireNamespace("tidyverse", quietly = TRUE)) install.packages("tidyverse")
if (!requireNamespace("here", quietly = TRUE)) install.packages("here")
if (!requireNamespace("glue", quietly = TRUE)) install.packages("glue")
if (!requireNamespace("scales", quietly = TRUE)) install.packages("scales")

mapp_environment_fil = "g:/skript/projekt/environments/" # OBS: Får ej ändras
repo_namn = "naringslivet_i_Dalarna" # OBS: Får ej ändras

source("G:/skript/jon/Funktioner/func_markdown.R") # Läser in en funktion som används för att plocka ut max och min värden från datan. Används i rmarkdown-rapporten för att slippa uppdatera text varje gång data uppdateras.

if(uppdatera_data == TRUE){
  
  output_mapp_figur = here::here("figurer","/")
  
  cat("Hämtning av data påbörjad\n")
  start_time <- Sys.time()
  
  # Antal företag uppdelat på omsättning (från SCB:s företagsdatabas)
  source(here::here("skript","diag_foretag_oms_anst_fdb.R"), encoding="UTF-8")
  gg_fdb_oms_anst <- diag_fdb_omsattning_mm(skriv_diagramfil = spara_figurer,
                                              output_mapp = output_mapp_figur,
                                              returnera_data_rmarkdown = TRUE)
  
  
  # Förvärvsarbetande från 1990 till senaste år. Både antal och förändring (från första till sista)
  source("https://raw.githubusercontent.com/Region-Dalarna/diagram/main/diagram_forvarvsarbetande_90_senastear_SCB.R")
  gg_forv_90 <- rdverktyg::funktion_upprepa_forsok_om_fel(function() {
    diagram_forvarvsarbetande_90(output_mapp_figur = output_mapp_figur,
                                 spara_figur = spara_figurer,
                                 diag_antal = TRUE,
                                 diag_forandring = TRUE,
                                 returnera_figur = TRUE,
                                 returnera_data = TRUE,
                                 vald_farg = rddiagram::diagramfarger("rus_sex"))
  }, hoppa_over = hoppa_over_felhantering)
  
  storsta_bransch_varde_senaste_ar <- get_extremes_by_year(forvarvsarbetande_90_senastear, antal, Näringsgren, år,accuracy = 1) |> 
    dplyr::slice_max(år, n = 1)
  
  storsta_bransch_varde_forsta_ar <- get_extremes_by_year(forvarvsarbetande_90_senastear, antal, Näringsgren, år,accuracy = 1) |> 
    dplyr::slice_min(år, n = 1)
  
  bransch_storsta_forandring_varde <- get_extremes_by_year(forvarvsarbetande_90_forandring, skillnad, Näringsgren, år,accuracy = 1) |> 
    dplyr::slice_max(år, n = 1)
  
  
  # Antal aktiva, nystartade och nedlagda företag uppdelat på bransch (Tillväxtanalys)
  source(here::here("skript","diag_aktiva_foretag_mm_tva.R"), encoding="UTF-8")
  gg_aktiva_foretag <- rdverktyg::funktion_upprepa_forsok_om_fel( function() {diag_aktiva_foretag_bransch_lan(cont_klartext = "Antal aktiva företag",
                                                                                                   skriv_diagramfil = spara_figurer,
                                                                                                   output_mapp = output_mapp_figur,
                                                                                                   diag_facet = TRUE,
                                                                                                   returnera_data_rmarkdown = TRUE)
  }, hoppa_over = hoppa_over_felhantering)
  
  antal_aktiva_foretag_bransch_varde <- get_extremes_by_year(antal_aktiva_foretag_df, varde, bransch, år,accuracy = 1) |> 
    dplyr::slice_max(år, n = 1)
  
  gg_nyetablerade_foretag <- rdverktyg::funktion_upprepa_forsok_om_fel( function() {diag_aktiva_foretag_bransch_lan(cont_klartext = "Antal nyetablerade företag",
                                                                                                    skriv_diagramfil = spara_figurer,
                                                                                                    diagram_capt = "Källa: Tillväxtanalys. Bearbetning: Samhällsanalys, Region Dalarna.\nMed nyetablerade företag menas de företag som är helt nybildade eller har återupptagits efter att ha varit vilande i minst två år.",
                                                                                                    output_mapp = output_mapp_figur,
                                                                                                    returnera_data_rmarkdown = TRUE)
  }, hoppa_over = hoppa_over_felhantering)
  
  antal_nyetablerade_foretag_bransch_varde <- get_extremes_by_year(antal_nyetablerade_foretag_df, varde, bransch, år,accuracy = 1) |> 
    dplyr::slice_max(år, n = 1)

  gg_nedlagda_foretag <- rdverktyg::funktion_upprepa_forsok_om_fel( function() {diag_aktiva_foretag_bransch_lan(cont_klartext = "Antal nedlagda företag",
                                                                                                         skriv_diagramfil = spara_figurer,
                                                                                                         diagram_capt = "Källa: Tillväxtanalys. Bearbetning: Samhällsanalys, Region Dalarna.",
                                                                                                         output_mapp = output_mapp_figur,
                                                                                                         returnera_data_rmarkdown = TRUE)
  }, hoppa_over = hoppa_over_felhantering)
  
  antal_nedlagda_foretag_bransch_varde <- get_extremes_by_year(antal_nedlagda_foretag_df, varde, bransch, år,accuracy = 1) |>
    dplyr::slice_max(år, n = 1)

  # Motsvarande fast uppdelat på storleksklass istället för bransch
  source(here::here("skript","diag_aktiva_foretag_mm_storleksklass_tva.R"), encoding="UTF-8")
  gg_aktiva_foretag_storleksklass <- rdverktyg::funktion_upprepa_forsok_om_fel( function() {diag_aktiva_foretag_storleksklass_lan(cont_klartext = "Antal aktiva företag",
                                                                                                   skriv_diagramfil = spara_figurer,
                                                                                                   output_mapp = output_mapp_figur,
                                                                                                   diag_facet = FALSE,
                                                                                                   #visa_dataetiketter = TRUE,
                                                                                                   returnera_data_rmarkdown = TRUE)
  }, hoppa_over = hoppa_over_felhantering)
  
  antal_aktiva_foretag_storleksklass_varde <- get_extremes_by_year(antal_aktiva_foretagstorleksklass_df, varde, storleksklass, år,accuracy = 1) |> 
    dplyr::slice_max(år, n = 1)
  
  # Förädlingsvärde
  source(here::here("skript","diag_fek_bransch_fran_2022_korrekt.R"), encoding="UTF-8")
  gg_foradlingsvarde_bransch <- rdverktyg::funktion_upprepa_forsok_om_fel( function() {diag_fek_bransch_lan_scb(skriv_diagramfil = spara_figurer,
                                                                                                     output_mapp = output_mapp_figur,
                                                                                                     returnera_data_rmarkdown = TRUE)
  }, hoppa_over = hoppa_over_felhantering)
  
  foradlingsvarde_varde <- get_extremes_by_year(foradlingsvarde_df, varde, Branschgrupp, år,accuracy = 1) |> 
    dplyr::slice_max(år, n = 1)
  
  foradlingsvarde_varde_forsta_ar <- get_extremes_by_year(foradlingsvarde_df, varde, Branschgrupp, år,accuracy = 1,specific_region = foradlingsvarde_varde$highest_grupp) |> 
    dplyr::slice_min(år, n = 1)
  
  forandring_foradlingsvarde_varde = round((log(foradlingsvarde_varde$highest_value_num/foradlingsvarde_varde_forsta_ar$highest_value_num))*100,0)
  
  
  # Nettoomsättning
  source(here::here("skript","diag_fek_bransch_fran_2022_korrekt.R"), encoding="UTF-8")
  gg_nettoomsattning_bransch <- rdverktyg::funktion_upprepa_forsok_om_fel( function() {diag_fek_bransch_lan_scb(cont_klartext = "Nettoomsättning exkl. merchantingkostnader, mnkr",
                                                                                                     skriv_diagramfil = spara_figurer,
                                                                                                     output_mapp = output_mapp_figur,
                                                                                                     returnera_data_rmarkdown = TRUE)
  }, hoppa_over = hoppa_over_felhantering)
  
  nettoomsattning_varde <- get_extremes_by_year(nettoomsattning_df, varde, Branschgrupp, år,accuracy = 1,specific_region = "Handel") |> 
    dplyr::slice_max(år, n = 1)
  
  nettoomsattning_varde_forsta_ar <- get_extremes_by_year(nettoomsattning_df, varde, Branschgrupp, år,accuracy = 1,specific_region = nettoomsattning_varde$highest_grupp) |> 
    dplyr::slice_min(år, n = 1)
  
  forandring_nettoomsattning_varde = round((log(nettoomsattning_varde$highest_value_num/nettoomsattning_varde_forsta_ar$highest_value_num))*100,0)

  # Antal anställda
  source(here::here("skript","diag_fek_bransch_fran_2022_korrekt.R"), encoding="UTF-8")
  gg_antal_anstallda_bransch <- rdverktyg::funktion_upprepa_forsok_om_fel( function() {diag_fek_bransch_lan_scb(cont_klartext = "Antal anställda",
                                                                                                     skriv_diagramfil = spara_figurer,
                                                                                                     output_mapp = output_mapp_figur,
                                                                                                     returnera_data_rmarkdown = TRUE)
  }, hoppa_over = hoppa_over_felhantering)
  
  antal_anstallda_varde <- get_extremes_by_year(antal_anstallda_df, varde, Branschgrupp, år,accuracy = 1) |> 
    dplyr::slice_max(år, n = 1)
  
  # Antal arbetsställen
  source(here::here("skript","diag_fek_bransch_fran_2022_korrekt.R"), encoding="UTF-8")
  gg_arbetsstallen_bransch <- rdverktyg::funktion_upprepa_forsok_om_fel( function() {diag_fek_bransch_lan_scb(cont_klartext = "Antal arbetsställen (lokala verksamheter)",
                                                                                                                skriv_diagramfil = spara_figurer,
                                                                                                                output_mapp = output_mapp_figur,
                                                                                                                returnera_data_rmarkdown = TRUE)
  }, hoppa_over = hoppa_over_felhantering)
  
  antal_arbetsstallen_varde <- get_extremes_by_year(antal_arbetsstallen_lokala_verksamheter_df, varde, Branschgrupp, år,accuracy = 1) |> 
    dplyr::slice_max(år, n = 1)
  
  # Produktivitet (BRP/Sysselsatt) - 2 diagram
  source("https://raw.githubusercontent.com/Region-Dalarna/uppfoljning_dalastrategin/refs/heads/main/Skript/diagram_BRP.R")
  gg_brp_per_sysselsatt <- rdverktyg::funktion_upprepa_forsok_om_fel( function() {diagram_brp_sysselsatt(region_vekt = "20",
                                                                                              output_mapp = output_mapp_figur,
                                                                                              returnera_data = TRUE,
                                                                                              ggobjektfilnamn_utan_tid = TRUE,
                                                                                              spara_figur = spara_figurer)
  }, hoppa_over = hoppa_over_felhantering)
  
  # Tillväxt
  source("https://raw.githubusercontent.com/Region-Dalarna/diagram/refs/heads/main/diag_brp_per_inv_scb.R")
  gg_brp_invanare <- rdverktyg::funktion_upprepa_forsok_om_fel( function() { diag_brp_per_inv_scb(region_vekt = "20",
                                                                                       output_mapp = output_mapp_figur,
                                                                                       returnera_data_rmarkdown  = TRUE,
                                                                                       skriv_diagramfil = spara_figurer)
  }, hoppa_over = hoppa_over_felhantering)
  
  tillvaxt_max_ar <- max(brp_lan_df$år)
  
  brp_per_invanare_varde <- get_extremes_by_year(data = brp_lan_df, value_var =  `BRP per invånare, löpande priser, tkr`, region_var = region, year_var = år,accuracy = 1,specific_region = c("Dalarna"),) |> 
    dplyr::slice_max(år, n = 1) 
  
  brp_per_invanare_norrbotten <- plyr::round_any(brp_lan_df |> dplyr::filter(region == "Norrbotten", år == max(år)) |> dplyr::pull(`BRP per invånare, löpande priser, tkr`),10)
 
  # Utländskt ägande - antal anställda
  source(here::here("skript","diag_utlanskt_agande_anstallda_arbetsstallen.R"), encoding="UTF-8")
  gg_utlandskt_agande_anstallda <- rdverktyg::funktion_upprepa_forsok_om_fel( function() {diag_utlandskt_agande_bransch_land(cont_klartext = "Antal anställda",
                                                                                                                  skriv_diagramfil = spara_figurer,
                                                                                                                  output_mapp = output_mapp_figur,
                                                                                                                  returnera_data_rmarkdown = TRUE)
  }, hoppa_over = hoppa_over_felhantering)
  
  utlandskt_agande_anstallda_bransch_varde <- get_extremes_by_year(antal_anstallda_utlandskt_agande_bransch_df, varde, Branschgrupp, år,accuracy = 1) |> 
    dplyr::slice_max(år, n = 1)
  
  utlandskt_agande_anstallda_land_varde <- get_extremes_by_year(antal_anstallda_utlandskt_agande_land_df, varde, Land, år,accuracy = 1) |> 
    dplyr::slice_max(år, n = 1)
  
  # Utländskt ägande - antal arbetsställen
  source(here::here("skript","diag_utlanskt_agande_anstallda_arbetsstallen.R"), encoding="UTF-8")
  gg_utlandskt_agande_arbetsstallen <- rdverktyg::funktion_upprepa_forsok_om_fel( function() {diag_utlandskt_agande_bransch_land(cont_klartext = "Antal arbetsställen",
                                                                                                                      skriv_diagramfil = spara_figurer,
                                                                                                                      output_mapp = output_mapp_figur,
                                                                                                                      returnera_data_rmarkdown = TRUE)
  }, hoppa_over = hoppa_over_felhantering)
  
  utlandskt_agande_arbetsstallen_bransch_varde <- get_extremes_by_year(antal_arbetsstallen_utlandskt_agande_bransch_df, varde, Branschgrupp, år,accuracy = 1) |> 
    dplyr::slice_max(år, n = 1)
  
  utlandskt_agande_arbetsstallen_land_varde <- get_extremes_by_year(antal_arbetsstallen_utlandskt_agande_land_df, varde, Land, år,accuracy = 1) |> 
    dplyr::slice_max(år, n = 1)
  
  # Sparar global environment i R. Detta för att man skall slippa hämta data varje gång
  save.image(file = glue::glue("{mapp_environment_fil}{repo_namn}.RData"))
  
  end_time <- Sys.time()
  elapsed_time <- as.numeric(difftime(end_time, start_time, units = "mins"))
  cat(sprintf("Hämtning av data klar: Det tog %.2f minuter.", elapsed_time))
  cat("\n\n")
  
  
} else {
  load(glue::glue("{mapp_environment_fil}{repo_namn}.RData"))
}

# Går inte att ladda in från global environment, så skapas alltid här i slutet
# Största arbetsgivare - 1 diagram
source(here::here("skript","storsta_arbetsgivare_tabell_ny.R"), encoding="UTF-8")
gg_storsta_arbetsgivare <- rdverktyg::funktion_upprepa_forsok_om_fel( function() {diag_storsta_arbetsgivare(returnera_data = TRUE)
}, hoppa_over = hoppa_over_felhantering)

storsta_arbetsgivare_privat_varde <- get_extremes_by_year(storsta_arbetsgivare_df, `Antal anställda (privat)`, `Arbetsgivare (privat)`, år,accuracy = 1) |> 
  dplyr::slice_max(år, n = 1)

storsta_arbetsgivare_offentlig_varde <- get_extremes_by_year(storsta_arbetsgivare_df, `Antal anställda (offentlig)`, `Arbetsgivare (offentlig)`, år,accuracy = 1) |> 
  dplyr::slice_max(år, n = 1)





