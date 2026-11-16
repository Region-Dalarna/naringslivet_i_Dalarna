diag_brp_per_inv_scb <- function(
    region_vekt = "20",      # Val av region. Finns: "00", "01", "03", "04", "05", "06", "07", "08", "09", "10", "12", "13", "14", "17", "18", "19", "20", "21", "22", "23", "24", "25", "RIKS1", "RIKS2", "RIKS3", "RIKS4", "RIKS5", "RIKS6", "RIKS7", "RIKS8", "90"
    cont_klartext = "BRP per invånare, löpande priser, tkr",       #  Används för länsjämförelsen. Finns: "BRP, löpande priser, mnkr", "BRP, volymutveckling i procent", "BRP per invånare, löpande priser, tkr", "BRP per sysselsatt, löpande priser, tkr", "Medelantal sysselsatta, personer i 1000-tal", "Egentlig lön, löpande priser, mnkr"
    tid_koder = "*",       # Används för länsjämförelsen. "*" = alla år, "9999" = senaste. Tidsserien hämtar alltid alla år.
    diagram_capt = "Källa: SCB:s öppna statistikdatabas\nBearbetning: Samhällsanalys, Region Dalarna",
    visa_dataetiketter = FALSE,
    diag_fargvekt = NA,
    ta_med_logga = TRUE,
    logga_sokvag = NA,
    output_mapp = NA,
    skriv_diagramfil = TRUE,
    returnera_data_rmarkdown = FALSE,
    excelfil_mapp = NA,      # anges om man vill exportera en excelfil med uttaget, den mapp man vill spara excelfilen till
    excel_filnamn = "brp_per_inv.xlsx",      # filnamn för excelfil som exporteras om excel_filnamn och output_mapp anges
    demo = FALSE,             # sätts till TRUE om man bara vill se ett exempel på diagrammet i webbläsaren och inget annat
    diag_lansjmfr_valt_ar = TRUE,
    diag_valt_lan_riket_tidsserie = TRUE,
    tidsserie_matt = "per_syss"   # "per_syss" = BRP per sysselsatt, "per_inv" = BRP per invånare, båda i fasta priser
) {
  
  # ==============================================================================================================================
  #
  # Skriver ut diagram med BRP per invånare som en länsjämförelse för senaste
  # året (löpande priser), samt en tidsserie för valt län jämfört med riket
  # med real utveckling (fasta priser, index) av BRP per sysselsatt eller
  # BRP per invånare.
  #
  # Fasta priser räknas fram med SCB:s volymutveckling för BRP, med senaste
  # året som referensår:
  #   nivå_ref * (volymindex_t / volymindex_ref) * (nämnare_ref / nämnare_t)
  # där nämnaren är medelantal sysselsatta respektive befolkning (härledd som
  # BRP mnkr / BRP per invånare tkr).
  #
  # ==============================================================================================================================
  
  # om parametern demo är satt till TRUE så öppnas en flik i webbläsaren med ett exempel på hur diagrammet ser ut och därefter avslutas funktionen
  # demofilen måste läggas upp på webben för att kunna öppnas, vi lägger den på Region Dalarnas github-repo som heter utskrivna_diagram
  # OBS: tidsseriediagrammet har nytt filnamn (brp_per_syss_fast_tidsserie_...), demofilen behöver läggas upp på nytt.
  if (demo){
    demo_url <-
      c("https://region-dalarna.github.io/utskrivna_diagram/brp_per_inv_jmfr_lan_ar2022.png",
        "https://region-dalarna.github.io/utskrivna_diagram/brp_per_inv_tidsserie_20_ar2022.png")
    purrr::walk(demo_url, ~browseURL(.x))
    if (length(demo_url) > 1) cat(paste0(length(demo_url), " diagram har öppnats i webbläsaren."))
    rdverktyg::stop_tyst()
  }
  
  # Bara paket, ingen source() mot funktioner-/hamta_data-reporna och inget
  # p_load(tidyverse). Anropas med fullt namespace (dplyr::filter() osv.) i
  # stället för library().
  if (!requireNamespace("rddiagram", quietly = TRUE)) {
    remotes::install_github("Region-Dalarna/rdpaket", subdir = "packages/rddiagram")
  }
  if (!requireNamespace("rdverktyg", quietly = TRUE)) {
    remotes::install_github("Region-Dalarna/rdpaket", subdir = "packages/rdverktyg")
  }
  if (!requireNamespace("pxweb2r", quietly = TRUE)) remotes::install_github("FaluPeppe/pxweb2r")
  if (!requireNamespace("glue", quietly = TRUE)) install.packages("glue")
  if (!requireNamespace("openxlsx", quietly = TRUE)) install.packages("openxlsx")
  if (!requireNamespace("tidyr", quietly = TRUE)) install.packages("tidyr")
  # dplyr/purrr/stringr följer med som beroenden till rddiagram/rdverktyg.
  
  if (!tidsserie_matt %in% c("per_syss", "per_inv")) {
    stop("tidsserie_matt måste vara \"per_syss\" eller \"per_inv\".")
  }
  
  # om ingen färgvektor är medskickad, använd rddiagram::diagramfarger("rus_sex")
  if (all(is.na(diag_fargvekt))) {
    diag_fargvekt <- rddiagram::diagramfarger("rus_sex")
  }
  
  if (all(is.na(output_mapp))) {
    if (dir.exists(rdverktyg::utskriftsmapp())) {
      output_mapp <- rdverktyg::utskriftsmapp()
    } else {
      stop("Ingen output-mapp angiven, kör funktionen igen och ge parametern output-mapp ett värde.")
    }
  }
  
  # Tomma listor från start så att return() fungerar oavsett vilka diagram som skapas
  ett_diagram  <- list()
  ett_diagram2 <- list()
  
  # ==============================================================================================================================
  # Länsjämförelse, senaste året (löpande priser)
  # ==============================================================================================================================
  
  if (diag_lansjmfr_valt_ar) {
    
    # hamta_data-repots hamta_brp_lan_region_tid_NR0105ENS2010T01A_scb.R (v1:
    # NR/NR0105/NR0105A/NR0105ENS2010T01A) hämtas här direkt via
    # v2-motsvarigheten TAB3138. Ingen CKM-uppdelning för den här tabellen.
    brp_lan_df <- rdverktyg::suppress_specific_warning(
      pxweb2r::pxweb2_get_data(
        table = "TAB3138",
        query = list(
          Region = rdverktyg::hamtaAllaLan(TRUE),
          ContentsCode = cont_klartext,
          Tid = tid_koder
        ), quiet = TRUE) |>
        dplyr::rename(regionkod = region_kod) |>
        dplyr::rename(!!cont_klartext := value) |>
        dplyr::select(-tabellinnehåll) |>
        dplyr::mutate(region = rdverktyg::skapa_kortnamn_lan(region, TRUE))
    )
    
    if (!is.na(excelfil_mapp) & !is.na(excel_filnamn)){
      openxlsx::write.xlsx(brp_lan_df, paste0(excelfil_mapp, excel_filnamn), overwrite = TRUE)
    }
    
    if (returnera_data_rmarkdown == TRUE){
      assign("brp_lan_df", brp_lan_df, envir = .GlobalEnv)
    }
    
    diagramtitel <- glue::glue("BRP per invånare per län år {max(brp_lan_df$år)}")
    diagramfil <- glue::glue("brp_per_inv_jmfr_lan_ar{max(brp_lan_df$år)}.png")
    
    gg_obj <- rddiagram::SkapaStapelDiagram(
      skickad_df = brp_lan_df |>
        dplyr::mutate(fokus = dplyr::case_when(regionkod %in% region_vekt ~ 1,
                                               regionkod == "00" ~ 2,
                                               TRUE ~ 0)) |>
        dplyr::filter(år == max(år)),
      skickad_x_var = "region",
      skickad_y_var = cont_klartext,
      diagram_titel = diagramtitel,
      diagram_capt = diagram_capt,
      x_axis_sort_value = TRUE,
      x_var_fokus = "fokus",
      stodlinjer_avrunda_fem = TRUE,
      filnamn_diagram = diagramfil,
      dataetiketter = visa_dataetiketter,
      manual_x_axis_text_vjust = 1,
      manual_x_axis_text_hjust = 1,
      manual_color = diag_fargvekt,
      output_mapp = output_mapp,
      lagg_pa_logga = ta_med_logga,
      logga_path = logga_sokvag,
      skriv_till_diagramfil = skriv_diagramfil
    )
    
    ett_diagram <- list(gg_obj)
    names(ett_diagram) <- stringr::str_remove(diagramfil, "\\.png")
  }
  
  # ==============================================================================================================================
  # Tidsserie valt län och riket, real utveckling (fasta priser, index)
  # ==============================================================================================================================
  
  if (diag_valt_lan_riket_tidsserie) {
    
    # Hämtar de variabler som behövs för att räkna fram BRP i fasta priser.
    # Alltid alla år (Tid = "*") eftersom volymindexet måste kedjas från första året.
    brp_tid_df <- rdverktyg::suppress_specific_warning(
      pxweb2r::pxweb2_get_data(
        table = "TAB3138",
        query = list(
          Region = unique(c(region_vekt, "00")),
          ContentsCode = c("BRP, löpande priser, mnkr",
                           "BRP, volymutveckling i procent",
                           "BRP per invånare, löpande priser, tkr",
                           "BRP per sysselsatt, löpande priser, tkr",
                           "Medelantal sysselsatta, personer i 1000-tal"),
          Tid = "*"
        ), quiet = TRUE) |>
        dplyr::rename(regionkod = region_kod) |>
        tidyr::pivot_wider(names_from = tabellinnehåll, values_from = value) |>
        dplyr::mutate(region = rdverktyg::skapa_kortnamn_lan(region, TRUE))
    )
    
    brp_tid_df <- brp_tid_df |>
      dplyr::group_by(regionkod, region) |>
      dplyr::arrange(år, .by_group = TRUE) |>
      dplyr::mutate(
        # Kedjat volymindex, första året = 1 (dess förändring mot året innan ignoreras)
        volym_index = cumprod(dplyr::if_else(år == min(år), 1,
                                             1 + `BRP, volymutveckling i procent` / 100)),
        # Befolkning härledd ur samma källa: BRP (mnkr -> tkr) / BRP per invånare (tkr)
        befolkning  = `BRP, löpande priser, mnkr` * 1000 /
          `BRP per invånare, löpande priser, tkr`,
        sysselsatta = `Medelantal sysselsatta, personer i 1000-tal`,
        ref = år == max(år),
        `BRP per sysselsatt, fasta priser, tkr` =
          `BRP per sysselsatt, löpande priser, tkr`[ref] *
          (volym_index / volym_index[ref]) * (sysselsatta[ref] / sysselsatta),
        `BRP per invånare, fasta priser, tkr` =
          `BRP per invånare, löpande priser, tkr`[ref] *
          (volym_index / volym_index[ref]) * (befolkning[ref] / befolkning)
      ) |>
      dplyr::ungroup() |>
      dplyr::mutate(fokus = dplyr::case_when(regionkod %in% region_vekt ~ 1,
                                             regionkod == "00" ~ 2,
                                             TRUE ~ 0))
    
    if (returnera_data_rmarkdown == TRUE) {
      assign("brp_tid_df", brp_tid_df, envir = .GlobalEnv)
    }
    
    if (tidsserie_matt == "per_syss") {
      y_var    <- "BRP per sysselsatt, fasta priser, tkr"
      matt_txt <- "BRP per sysselsatt"
      matt_fil <- "brp_per_syss"
    } else {
      y_var    <- "BRP per invånare, fasta priser, tkr"
      matt_txt <- "BRP per invånare"
      matt_fil <- "brp_per_inv"
    }
    
    diagramtitel <- glue::glue("Real förändring av {matt_txt} år {min(brp_tid_df$år)}-{max(brp_tid_df$år)}")
    diagramfil   <- glue::glue("{matt_fil}_fast_tidsserie_{paste(region_vekt, collapse = '_')}_ar{max(brp_tid_df$år)}.png")
    
    gg_obj <- rddiagram::SkapaLinjeDiagram(
      skickad_df = brp_tid_df |>
        dplyr::select(regionkod, region, år, fokus, dplyr::all_of(y_var)),
      skickad_x_var = "år",
      skickad_y_var = y_var,
      skickad_x_grupp = "region",
      diagram_titel = diagramtitel,
      diagram_capt = diagram_capt,
      stodlinjer_avrunda_fem = TRUE,
      filnamn_diagram = diagramfil,
      berakna_index = TRUE,
      manual_color = diag_fargvekt,
      output_mapp = output_mapp,
      lagg_pa_logga = ta_med_logga,
      logga_path = logga_sokvag,
      skriv_till_diagramfil = skriv_diagramfil
    )
    
    ett_diagram2 <- list(gg_obj)
    names(ett_diagram2) <- stringr::str_remove(diagramfil, "\\.png")
  }
  
  return(c(ett_diagram, ett_diagram2))
}
