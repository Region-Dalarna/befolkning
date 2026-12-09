shinyServer(function(input, output, session) {

  telemetri_server(telemetry, navigation_id = 'flikar', forsta_flik = 'Översikt')

  # ==== Gemensamma reaktiva uttryck ==========================================

  ar_span <- reactive(seq(input$ar_intervall[1], input$ar_intervall[2]))

  regionnamn     <- reactive(names(regionval)[match(input$region, regionval)])
  rel_kommunnamn <- reactive(names(rel_kommun_val)[match(input$rel_kommun, rel_kommun_val)])

  # Dynamiska rubriker: vald region läggs till där den inte framgår av
  # teckenförklaringen i diagrammet
  rubriker <- list(
    rubrik_folkmangd        = 'Folkmängdens utveckling',
    rubrik_komponenter      = 'Förändringens komponenter',
    rubrik_netton           = 'Netton över tid',
    rubrik_inrikes_flytt    = 'Flyttningar inom och utanför länet',
    rubrik_netto_aldersgrupp = 'Flyttnetto per åldersgrupp över tid',
    rubrik_utrikes          = 'Invandring och utvandring',
    rubrik_fodelseland_tid  = 'Utrikes födda efter födelseland',
    rubrik_fodda_doda       = 'Födda och döda',
    rubrik_prognos          = 'Prognoser mot faktisk utveckling',
    rubrik_avvikelse        = 'Prognosavvikelse över tid'
  )
  for (rubrik_id in names(rubriker)) {
    local({
      id_lokal <- rubrik_id
      output[[id_lokal]] <- renderText(paste0(rubriker[[id_lokal]], ' - ', regionnamn()))
    })
  }

  # rubrik_flyttnetto_alder och rubrik_utrikes_alder får med valt årsintervall
  # eftersom respektive diagram visar genomsnitt per år i det intervallet
  output$rubrik_flyttnetto_alder <- renderText({
    paste0('Inrikes flyttnetto per ålder - ', regionnamn(),
           ' år ', input$ar_intervall[1], '\u2013', input$ar_intervall[2])
  })
  output$rubrik_utrikes_alder <- renderText({
    paste0('Utrikes flyttnetto per ålder - ', regionnamn(),
           ' år ', input$ar_intervall[1], '\u2013', input$ar_intervall[2])
  })
  # Fruktsamheten visar alltid även riket - speglas i rubriken
  output$rubrik_fruktsamhet <- renderText({
    paste0('Summerad fruktsamhet - ', regionnamn(),
           if (input$region != '00') ' och riket' else '')
  })

  # Komponenterna i befolkningsförändringen. Alltid "Totalt" eftersom
  # födda saknar könsuppdelning - annars blir komponenterna ojämförbara.
  komponenter <- reactive({
    bind_rows(
      summera_ar(fodda)              %>% mutate(komponent = 'Födda',               riktning =  1),
      summera_ar(doda)               %>% mutate(komponent = 'Döda',                riktning = -1),
      summera_ar(invandring)         %>% mutate(komponent = 'Invandring',          riktning =  1),
      summera_ar(utvandring)         %>% mutate(komponent = 'Utvandring',          riktning = -1),
      summera_ar(inrikes_inflyttade) %>% mutate(komponent = 'Inrikes inflyttning', riktning =  1),
      summera_ar(inrikes_utflyttade) %>% mutate(komponent = 'Inrikes utflyttning', riktning = -1)
    ) %>%
      filter(regionkod == input$region, ar %in% ar_span()) %>%
      mutate(
        bidrag = varde * riktning,
        komponent = factor(komponent,
                           levels = c('Födda', 'Döda', 'Invandring', 'Utvandring',
                                      'Inrikes inflyttning', 'Inrikes utflyttning'))
      )
  })

  prognos_summerad <- reactive({
    req(input$valda_prognoser)
    prognos_utfall %>%
      filter(regionkod == input$region,
             prognos_ar %in% as.integer(input$valda_prognoser),
             !ar_totalrad(alder)) %>%
      filtrera_kon(input$kon) %>%
      group_by(prognos_ar, ar) %>%
      summarise(varde = sum(varde, na.rm = TRUE), .groups = 'drop') %>%
      mutate(prognos = paste('Prognos', prognos_ar))
  })

  # ==== Återanvändbara diagramfunktioner =====================================

  # Två linjeserier (t.ex. födda/döda eller invandring/utvandring) + nettostaplar
  fig_par_netto <- function(df_pos, df_neg, namn_pos, namn_neg, namn_netto) {
    df <- bind_rows(
      summera_ar(df_pos, input$kon) %>% mutate(serie = namn_pos),
      summera_ar(df_neg, input$kon) %>% mutate(serie = namn_neg)
    ) %>%
      filter(regionkod == input$region, ar %in% ar_span()) %>%
      mutate(serie = factor(serie, levels = c(namn_pos, namn_neg)))
    validate(need(nrow(df) > 0, 'Ingen data för valt urval.'))

    netto <- df %>%
      select(ar, serie, varde) %>%
      pivot_wider(names_from = serie, values_from = varde) %>%
      mutate(netto = .data[[namn_pos]] - .data[[namn_neg]])

    p <- ggplot() +
      geom_col_interactive(
        data = netto,
        aes(ar, netto,
            tooltip = paste0(namn_netto, ' ', ar, ': ', fmt(netto)),
            data_id = paste('netto', ar)),
        fill = rd_farg[['bla_blek']]) +
      geom_hline(yintercept = 0, color = rd_farg[['gra']], linewidth = 0.4) +
      geom_line(data = df, aes(ar, varde, color = serie), linewidth = 1) +
      geom_point_interactive(
        data = df,
        aes(ar, varde, color = serie,
            tooltip = paste0(serie, ' ', ar, ': ', fmt(varde)),
            data_id = paste(serie, ar)),
        size = 1.8) +
      scale_color_manual(values = unname(rd_farg[c('primary', 'gra_mork')])) +
      scale_y_continuous(labels = fmt) +
      scale_x_continuous(breaks = scales::pretty_breaks()) +
      labs(x = NULL, y = 'Antal personer', caption = kalla_scb) +
      theme_rd()

    skapa_girafe(p, hojd = 4.6)
  }

  # Flyttnetto per ettårsålder (genomsnitt per år i intervallet)
  fig_netto_alder <- function(df_in, df_ut) {
    prep <- function(df) {
      d <- df %>%
        filter(regionkod == input$region, ar %in% ar_span(), !ar_totalrad(alder)) %>%
        filtrera_kon(input$kon) %>%
        mutate(alder_num = parse_alder(alder))
      n_ar <- max(n_distinct(d$ar), 1)
      d %>%
        group_by(alder_num) %>%
        summarise(antal = sum(varde, na.rm = TRUE) / n_ar, .groups = 'drop')
    }
    df <- full_join(prep(df_in) %>% rename(inflode = antal),
                    prep(df_ut) %>% rename(utflode = antal),
                    by = 'alder_num') %>%
      mutate(across(c(inflode, utflode), ~replace_na(., 0)),
             netto = inflode - utflode,
             tooltip = paste0(alder_num, ' år',
                              '<br>Netto: ', fmt(netto),
                              '<br>Inflöde: ', fmt(inflode),
                              '<br>Utflöde: ', fmt(utflode)))
    validate(need(nrow(df) > 0, 'Ingen data för valt urval.'))

    p <- ggplot(df, aes(alder_num, netto, fill = netto >= 0)) +
      geom_col_interactive(aes(tooltip = tooltip, data_id = alder_num), width = 1) +
      geom_hline(yintercept = 0, color = rd_farg[['gra_mork']], linewidth = 0.3) +
      scale_fill_manual(values = c(`TRUE`  = rd_farg[['primary']],
                                   `FALSE` = rd_farg[['rod']]),
                        guide = 'none') +
      scale_y_continuous(labels = fmt) +
      labs(x = 'Ålder', y = 'Flyttnetto, genomsnitt per år', caption = kalla_scb) +
      theme_rd()

    skapa_girafe(p, hojd = 4.6)
  }

  # ==== Flik 1: Översikt =====================================================

  output$kpi_rad <- renderUI({
    folkm_df <- summera_ar(totfolkmangd, input$kon) %>%
      filter(regionkod == input$region)
    req(nrow(folkm_df) > 0)

    ar_sista <- max(folkm_df$ar[folkm_df$ar <= input$ar_intervall[2]])
    folkm    <- folkm_df$varde[folkm_df$ar == ar_sista]
    folkm_fg <- folkm_df$varde[folkm_df$ar == ar_sista - 1]
    delta    <- if (length(folkm_fg) == 1) folkm - folkm_fg else NA_real_

    # Komponent-KPI:er beräknas alltid för samtliga (födda saknar kön)
    arsvarde <- function(df) {
      d <- summera_ar(df) %>% filter(regionkod == input$region, ar == ar_sista)
      if (nrow(d) == 1) d$varde else NA_real_
    }
    fodelsenetto <- arsvarde(fodda) - arsvarde(doda)
    inrikes_netto <- arsvarde(inrikes_inflyttade) - arsvarde(inrikes_utflyttade)
    utrikes_netto <- arsvarde(invandring) - arsvarde(utvandring)

    signerad <- function(x) {
      if (is.na(x)) return('–')
      paste0(if (x >= 0) '+' else '\u2212', fmt(abs(x)))
    }
    kpi <- function(rubrik, varde, undertext = NULL, klass = NULL) {
      div(class = 'rd-kpi',
          div(class = 'rd-kpi__label', rubrik),
          div(class = 'rd-kpi__value', varde),
          if (!is.null(undertext))
            div(class = paste('rd-kpi__delta', klass), undertext))
    }

    div(class = 'rd-kpi-row rd-kpi-row--4',
        kpi(paste('Folkmängd', ar_sista), fmt(folkm),
            paste0(signerad(delta), ' sedan ', ar_sista - 1),
            if (!is.na(delta) && delta >= 0) 'up' else 'down'),
        kpi(paste('Födelsenetto', ar_sista), signerad(fodelsenetto),
            'födda minus döda'),
        kpi(paste('Inrikes flyttnetto', ar_sista), signerad(inrikes_netto),
            'inrikes in- minus utflyttning'),
        kpi(paste('Utrikes flyttnetto', ar_sista), signerad(utrikes_netto),
            'invandring minus utvandring'))
  })

  output$fig_folkmangd <- renderGirafe({
    if (isTRUE(input$jamfor_riket)) {
      visa_regioner <- unique(c(input$region, '20', '00'))
      df <- summera_ar(totfolkmangd, input$kon) %>%
        filter(regionkod %in% visa_regioner, ar %in% ar_span()) %>%
        group_by(region) %>%
        arrange(ar, .by_group = TRUE) %>%
        mutate(visat = 100 * varde / first(varde)) %>%
        ungroup() %>%
        mutate(tooltip = paste0(region, ' ', ar,
                                '<br>Index: ', fmt(visat, 1),
                                '<br>Folkmängd: ', fmt(varde)))
      ytitel <- paste0('Index (', input$ar_intervall[1], ' = 100)')
    } else {
      df <- summera_ar(totfolkmangd, input$kon) %>%
        filter(regionkod == input$region, ar %in% ar_span()) %>%
        mutate(visat = varde,
               tooltip = paste0(region, ' ', ar, '<br>Folkmängd: ', fmt(varde)))
      ytitel <- 'Folkmängd'
    }
    validate(need(nrow(df) > 0, 'Ingen data för valt urval.'))

    p <- ggplot(df, aes(ar, visat, color = region, group = region)) +
      geom_line(linewidth = 1) +
      geom_point_interactive(aes(tooltip = tooltip, data_id = paste(region, ar)),
                             size = 1.8) +
      scale_color_manual(values = unname(rd_farg[c('primary', 'bla_klar', 'gra_mork')])) +
      scale_y_continuous(labels = fmt) +
      scale_x_continuous(breaks = scales::pretty_breaks()) +
      labs(x = NULL, y = ytitel, caption = kalla_scb) +
      theme_rd() +
      (if (!isTRUE(input$jamfor_riket)) theme(legend.position = 'none') else theme())

    skapa_girafe(p, hojd = 4.6)
  })

  output$rubrik_pyramid <- renderText({
    paste0('Befolkningspyramid - ', regionnamn(), ' ', input$pyramid_ar)
  })

  output$fig_pyramid <- renderGirafe({
    df <- totfolkmangd %>%
      filter(regionkod == input$region, ar == input$pyramid_ar,
             !ar_totalrad(alder), !ar_totalrad(kon)) %>%
      mutate(alder_num = parse_alder(alder),
             kon_grupp = if_else(str_starts(str_to_lower(kon), 'm'), 'Män', 'Kvinnor')) %>%
      group_by(alder_num, kon_grupp) %>%
      summarise(varde = sum(varde, na.rm = TRUE), .groups = 'drop') %>%
      mutate(visat = if_else(kon_grupp == 'Män', -varde, varde),
             tooltip = paste0(kon_grupp, ', ', alder_num, ' år<br>Antal: ', fmt(varde)))
    validate(need(nrow(df) > 0, 'Ingen data för valt år.'))

    brytpunkter <- scales::pretty_breaks(5)(c(-max(df$varde), max(df$varde)))

    p <- ggplot(df, aes(x = visat, y = alder_num, fill = kon_grupp)) +
      geom_col_interactive(aes(tooltip = tooltip, data_id = paste(kon_grupp, alder_num)),
                           orientation = 'y', width = 1) +
      geom_vline(xintercept = 0, color = '#ffffff', linewidth = 0.3) +
      scale_fill_manual(values = farg_kon) +
      scale_x_continuous(breaks = brytpunkter, labels = function(x) fmt(abs(x))) +
      labs(x = 'Antal', y = 'Ålder', caption = kalla_scb) +
      theme_rd()

    skapa_girafe(p, hojd = 5.6)
  })

  # ==== Flik 2: Befolkningsförändring ========================================

  output$fig_komponenter <- renderGirafe({
    df <- komponenter()
    validate(need(nrow(df) > 0, 'Ingen data för valt urval.'))
    tot <- df %>% group_by(ar) %>% summarise(netto = sum(bidrag), .groups = 'drop')

    pal_komp <- setNames(
      unname(rd_farg[c('primary', 'gra', 'bla_klar', 'bla_ljus', 'bla_mork', 'bla_blek')]),
      levels(df$komponent)
    )

    p <- ggplot() +
      geom_col_interactive(
        data = df,
        aes(ar, bidrag, fill = komponent,
            tooltip = paste0(komponent, ' ', ar, '<br>Antal: ', fmt(varde)),
            data_id = paste(komponent, ar))) +
      geom_hline(yintercept = 0, color = rd_farg[['gra_mork']], linewidth = 0.3) +
      geom_line(data = tot, aes(ar, netto, group = 1),
                color = rd_farg[['gra_mork']], linewidth = 1) +
      geom_point_interactive(
        data = tot,
        aes(ar, netto,
            tooltip = paste0('Total förändring ', ar, ': ', fmt(netto)),
            data_id = paste('tot', ar)),
        color = rd_farg[['gra_mork']], size = 1.8) +
      scale_fill_manual(values = pal_komp) +
      scale_y_continuous(labels = fmt) +
      scale_x_continuous(breaks = scales::pretty_breaks()) +
      labs(x = NULL, y = 'Antal personer', caption = kalla_scb) +
      theme_rd()

    skapa_girafe(p, hojd = 5)
  })

  output$fig_netton <- renderGirafe({
    df <- komponenter() %>%
      mutate(grupp = case_when(
        komponent %in% c('Födda', 'Döda')             ~ 'Födelsenetto',
        komponent %in% c('Invandring', 'Utvandring')  ~ 'Utrikes flyttnetto',
        TRUE                                          ~ 'Inrikes flyttnetto')) %>%
      group_by(ar, grupp) %>%
      summarise(netto = sum(bidrag), .groups = 'drop')
    validate(need(nrow(df) > 0, 'Ingen data för valt urval.'))

    p <- ggplot(df, aes(ar, netto, color = grupp)) +
      geom_hline(yintercept = 0, color = rd_farg[['gra']], linewidth = 0.4) +
      geom_line(linewidth = 1) +
      geom_point_interactive(
        aes(tooltip = paste0(grupp, ' ', ar, ': ', fmt(netto)),
            data_id = paste(grupp, ar)),
        size = 1.8) +
      scale_color_manual(values = unname(rd_farg[c('primary', 'bla_klar', 'gra_mork')])) +
      scale_y_continuous(labels = fmt) +
      scale_x_continuous(breaks = scales::pretty_breaks()) +
      labs(x = NULL, y = 'Antal personer', caption = kalla_scb) +
      theme_rd()

    skapa_girafe(p, hojd = 4.4)
  })

  # ==== Flik 3: Inrikes flyttningar ==========================================

  output$fig_inrikes_flytt <- renderGirafe({
    prep <- function(df, riktning, tecken) {
      df %>%
        filter(regionkod == input$region, ar %in% ar_span(), !ar_totalrad(alder)) %>%
        filtrera_kon(input$kon) %>%
        group_by(ar) %>%
        summarise(`inom länet`  = sum(inom_lan,   na.rm = TRUE),
                  `övriga län`  = sum(ovriga_lan, na.rm = TRUE),
                  .groups = 'drop') %>%
        pivot_longer(-ar, names_to = 'omrade', values_to = 'antal') %>%
        mutate(riktning = riktning,
               visat    = antal * tecken,
               kategori = paste(riktning, omrade))
    }
    df <- bind_rows(prep(inflytt_lansgrans, 'Inflyttning', 1),
                    prep(utflytt_lansgrans, 'Utflyttning', -1))
    validate(need(nrow(df) > 0 && sum(abs(df$antal), na.rm = TRUE) > 0,
                  'Inget underlag för flyttningar inom/utanför länet för vald region.'))

    # På läns-/riksnivå (2-teckenskod: "20" eller "00") är "inom länet" bara
    # flyttar mellan kommuner i samma län - inte relevant för helheten, så de
    # tas bort ur både staplarna och nettolinjen.
    if (nchar(input$region) == 2) {
      df <- df %>% filter(omrade != 'inom länet')
    }
    kategorier_alla <- c('Inflyttning inom länet', 'Inflyttning övriga län',
                         'Utflyttning inom länet', 'Utflyttning övriga län')
    if (nchar(input$region) == 2) {
      kategorier_alla <- kategorier_alla[!str_detect(kategorier_alla, 'inom länet')]
    }
    df <- df %>%
      mutate(kategori = factor(kategori, levels = kategorier_alla))
    netto <- df %>% group_by(ar) %>% summarise(netto = sum(visat), .groups = 'drop')

    # Fast färgkarta per kategorinamn (inte per positionsordning i levels()),
    # så att t.ex. "Inflyttning övriga län" alltid har samma färg oavsett om
    # "inom länet"-kategorierna visas eller inte.
    pal_flytt_alla <- c(
      'Inflyttning inom länet'  = unname(rd_farg[['primary']]),
      'Inflyttning övriga län'  = unname(rd_farg[['bla_mork']]),
      'Utflyttning inom länet'  = unname(rd_farg[['bla_ljus']]),
      'Utflyttning övriga län'  = unname(rd_farg[['bla_blek']])
    )
    pal_flytt <- pal_flytt_alla[kategorier_alla]

    p <- ggplot() +
      geom_col_interactive(
        data = df,
        aes(ar, visat, fill = kategori,
            tooltip = paste0(kategori, ' ', ar, '<br>Antal: ', fmt(antal)),
            data_id = paste(kategori, ar))) +
      geom_hline(yintercept = 0, color = rd_farg[['gra_mork']], linewidth = 0.3) +
      geom_line(data = netto, aes(ar, netto, group = 1),
                color = rd_farg[['gra_mork']], linewidth = 1) +
      geom_point_interactive(
        data = netto,
        aes(ar, netto,
            tooltip = paste0('Inrikes flyttnetto ', ar, ': ', fmt(netto)),
            data_id = paste('netto', ar)),
        color = rd_farg[['gra_mork']], size = 1.8) +
      scale_fill_manual(values = pal_flytt) +
      scale_y_continuous(labels = function(x) fmt(abs(x))) +
      scale_x_continuous(breaks = scales::pretty_breaks()) +
      labs(x = NULL, y = 'Antal personer (utflyttning nedåt)', caption = kalla_scb) +
      theme_rd()

    skapa_girafe(p, hojd = 5)
  })

  output$fig_flyttnetto_alder <- renderGirafe({
    fig_netto_alder(inrikes_inflyttade, inrikes_utflyttade)
  })

  output$fig_netto_aldersgrupp <- renderGirafe({
    req(input$valda_aldersgrupper)
    # tabellinnehall förväntas innehålla "inflytt"/"utflytt" för de inrikes
    # serierna och "invandr"/"utvandr" för de utrikes - verifiera mot tabellen!
    df <- flyttar_aldersgrp %>%
      filter(regionkod == input$region, ar %in% ar_span(),
             alder %in% input$valda_aldersgrupper) %>%
      filtrera_kon(input$kon) %>%
      mutate(tecken = case_when(
        str_detect(str_to_lower(tabellinnehall), 'inflytt') ~  1,
        str_detect(str_to_lower(tabellinnehall), 'utflytt') ~ -1,
        TRUE ~ NA_real_)) %>%
      filter(!is.na(tecken)) %>%
      group_by(ar, alder) %>%
      summarise(netto = sum(varde * tecken, na.rm = TRUE), .groups = 'drop') %>%
      mutate(alder = factor(alder, levels = aldersgrupp_val))
    validate(need(nrow(df) > 0, 'Ingen data för valt urval.'))

    pal <- setNames(
      rep(unname(rd_farg[c('primary', 'bla_klar', 'bla_mork', 'bla_ljus', 'gra_mork', 'gra')]),
          length.out = nlevels(droplevels(df$alder))),
      levels(droplevels(df$alder))
    )

    p <- ggplot(df, aes(ar, netto, color = alder)) +
      geom_hline(yintercept = 0, color = rd_farg[['gra']], linewidth = 0.4) +
      geom_line(linewidth = 1) +
      geom_point_interactive(
        aes(tooltip = paste0(alder, ', ', ar, '<br>Flyttnetto: ', fmt(netto)),
            data_id = paste(alder, ar)),
        size = 1.8) +
      scale_color_manual(values = pal) +
      scale_y_continuous(labels = fmt) +
      scale_x_continuous(breaks = scales::pretty_breaks()) +
      labs(x = NULL, y = 'Inrikes flyttnetto', caption = kalla_scb) +
      theme_rd()

    skapa_girafe(p, hojd = 4.6)
  })

  output$rubrik_aldersgrupp_ar <- renderText({
    paste0('Flyttnetto per åldersgrupp - ', regionnamn(), ' ', input$flyttgrp_ar)
  })

  output$fig_aldersgrupp_ar <- renderGirafe({
    req(input$flyttgrp_ar)
    df <- flyttar_aldersgrp %>%
      filter(regionkod == input$region, ar == as.integer(input$flyttgrp_ar),
             !ar_totalrad(alder)) %>%
      filtrera_kon(input$kon) %>%
      mutate(tecken = case_when(
        str_detect(str_to_lower(tabellinnehall), 'inflytt') ~  1,
        str_detect(str_to_lower(tabellinnehall), 'utflytt') ~ -1,
        TRUE ~ NA_real_)) %>%
      filter(!is.na(tecken)) %>%
      group_by(alder) %>%
      summarise(inflode = sum(varde[tecken == 1],  na.rm = TRUE),
                utflode = sum(varde[tecken == -1], na.rm = TRUE),
                .groups = 'drop') %>%
      mutate(netto = inflode - utflode,
             alder = factor(alder, levels = aldersgrupp_val),
             tooltip = paste0(alder,
                              '<br>Netto: ', fmt(netto),
                              '<br>Inflyttade: ', fmt(inflode),
                              '<br>Utflyttade: ', fmt(utflode)))
    validate(need(nrow(df) > 0, 'Ingen data för valt år.'))

    # Ljusgrå bakgrundsstaplar för bruttoflödena (inflyttning positivt, utflyttning
    # negativt) i två nyanser, med de vanliga blå/röda nettostaplarna smalare
    # ovanpå. Åldersgrupperna ligger på den lodräta axeln och antal/netto på
    # den vågräta.
    p <- ggplot(df) +
      geom_col(aes(x = inflode, y = alder, fill = 'Inflyttning (brutto)'), width = 0.75) +
      geom_col(aes(x = -utflode, y = alder, fill = 'Utflyttning (brutto)'), width = 0.75) +
      geom_col_interactive(
        aes(x = netto, y = alder,
            fill = if_else(netto >= 0, 'Flyttnetto, positivt', 'Flyttnetto, negativt'),
            tooltip = tooltip, data_id = alder),
        width = 0.4) +
      geom_vline(xintercept = 0, color = rd_farg[['gra_mork']], linewidth = 0.3) +
      scale_fill_manual(values = c('Inflyttning (brutto)'   = '#e6e6e6',
                                   'Utflyttning (brutto)'   = '#c9c9c9',
                                   'Flyttnetto, positivt'   = unname(rd_farg[['primary']]),
                                   'Flyttnetto, negativt'   = unname(rd_farg[['rod']])),
                        name = NULL,
                        breaks = c('Inflyttning (brutto)', 'Utflyttning (brutto)',
                                   'Flyttnetto, positivt', 'Flyttnetto, negativt')) +
      scale_x_continuous(labels = function(x) fmt(abs(x))) +
      labs(y = NULL, x = 'Antal personer / flyttnetto', caption = kalla_scb) +
      theme_rd()

    # Stående format (högre än brett) enligt önskemål, istället för det
    # liggande standardformatet i skapa_girafe().
    skapa_girafe(p, hojd = 7.5, bredd = 6)
  })

  # ==== Flik 4: Flyttrelationer ==============================================

  output$rubrik_flyttrel <- renderText({
    paste0('Flyttmönster till och från ', rel_kommunnamn())
  })
  output$rubrik_karta_kommun <- renderText({
    paste0('Relationskommuner - ', rel_kommunnamn())
  })
  output$rubrik_karta_lan <- renderText({
    paste0('Relationslän - ', rel_kommunnamn())
  })
  output$rubrik_flyttrel_tabell <- renderText({
    paste0('Största flyttrelationerna - ', rel_kommunnamn())
  })

  flyttrel_urval <- reactive({
    req(input$rel_kommun, input$rel_alder, input$rel_ar)
    # "Dalarna" (kod "20") summerar samtliga Dalakommuner, inklusive flyttar
    # mellan dem - annars filtreras på en enskild kommun som vanligt.
    df_bas <- if (input$rel_kommun == '20') {
      flyttrelationer %>% filter(substr(kommun, 1, 2) == '20')
    } else {
      flyttrelationer %>% filter(kommun == input$rel_kommun)
    }
    df <- df_bas %>%
      filter(ar >= input$rel_ar[1], ar <= input$rel_ar[2],
             alder_grp %in% input$rel_alder) %>%
      mutate(typ = case_when(
        str_starts(str_to_lower(flytt_typ), 'in') ~ 'Inflyttning',
        str_starts(str_to_lower(flytt_typ), 'ut') ~ 'Utflyttning',
        TRUE ~ NA_character_)) %>%
      filter(!is.na(typ)) %>%
      group_by(relationskommun, relationskommun_namn, typ) %>%
      summarise(antal = sum(antal, na.rm = TRUE), .groups = 'drop') %>%
      pivot_wider(names_from = typ, values_from = antal, values_fill = 0)

    if (!'Inflyttning' %in% names(df)) df$Inflyttning <- 0
    if (!'Utflyttning' %in% names(df)) df$Utflyttning <- 0
    df %>% mutate(Flyttnetto = Inflyttning - Utflyttning)
  })

  # Länsnivå: aggregera relationskommunerna på länskod (två första siffrorna)
  flyttrel_lan <- reactive({
    flyttrel_urval() %>%
      mutate(lankod = substr(relationskommun, 1, 2)) %>%
      group_by(lankod) %>%
      summarise(across(c(Inflyttning, Utflyttning, Flyttnetto), sum),
                .groups = 'drop')
  })

  # ---- Kartorna byggs i två steg så att zoomläget bevaras: ----
  # 1) renderLeaflet ritar en statisk baskarta EN gång (bakgrund, vy, hemknapp)
  # 2) en observer uppdaterar polygoner och teckenförklaring via leafletProxy
  #    när urvalet eller vald flyttyp ändras - utan att röra zoom/panorering

  # Sverige fyller kartan på höjden (ca 14 breddgrader), därför fraktionell zoom (zoomSnap) mellan 4 och 5
  start_vy <- list(lng = 16.5, lat = 62.2, zoom = 4.5)

  bas_karta <- function() {
    leaflet(options = leafletOptions(zoomSnap = 0.25, zoomDelta = 0.5)) %>%
      rdshinyappar::lagg_till_bakgrundskarta(etikett_opacitet = 0.3) %>%
      setView(lng = start_vy$lng, lat = start_vy$lat, zoom = start_vy$zoom) %>%
      addEasyButton(easyButton(
        icon    = '<span style="font-size:17px;line-height:26px;">&#8962;</span>',
        title   = 'Återgå till utgångsläget',
        onClick = htmlwidgets::JS(sprintf(
          'function(btn, map){ map.setView([%f, %f], %f); }',
          start_vy$lat, start_vy$lng, start_vy$zoom))
      )) %>%
      htmlwidgets::onRender("
      function(el, x) {
        var map = this;
        map.on('tooltipopen', function(e) {
          map.eachLayer(function(layer) {
            if (layer !== e.layer && layer.isTooltipOpen && layer.isTooltipOpen()) {
              layer.closeTooltip();
            }
          });
        });
      }
    ")
  }

  output$karta_flyttrel_kommun <- renderLeaflet(bas_karta())
  output$karta_flyttrel_lan    <- renderLeaflet(bas_karta())

  # Rita baskartorna direkt vid start även om fliken inte är öppnad ännu,
  # annars går proxy-uppdateringarna förlorade
  outputOptions(output, 'karta_flyttrel_kommun', suspendWhenHidden = FALSE)
  outputOptions(output, 'karta_flyttrel_lan',    suspendWhenHidden = FALSE)

  # Gemensam uppdaterare för kommun- och länskartan.
  # geo_joined måste ha kolumnerna Inflyttning/Utflyttning/Flyttnetto + visningsnamn
  uppdatera_flyttkarta <- function(karta_id, geo_joined, markera_vald = FALSE) {
    namn_vald <- rel_kommunnamn()
    vals <- geo_joined[[input$rel_typ]]

    # Leaflets hover-etiketter kan i sällsynta fall bli kvarhängande ("frysta")
    # när polygonerna byts ut medan muspekaren är kvar över kartan - be
    # webbläsaren explicit stänga alla öppna etiketter innan omritningen.
    session$sendCustomMessage('rd_stang_tooltips', karta_id)

    if (input$rel_typ == 'Flyttnetto') {
      maxabs <- max(abs(vals), na.rm = TRUE)
      if (!is.finite(maxabs) || maxabs == 0) maxabs <- 1
      pal  <- colorNumeric(c(rd_farg[['rod']], '#f7f9fa', rd_farg[['primary']]),
                           domain = c(-maxabs, maxabs))
      fyll <- pal(vals)
      legend_pal  <- pal
      legend_vals <- c(-maxabs, maxabs)
      legend_fmt  <- labelFormat(big.mark = ' ')
    } else {
      # kvadratrotsskala så att de största relationerna inte dränker alla andra
      maxv <- max(vals, na.rm = TRUE)
      if (!is.finite(maxv) || maxv == 0) maxv <- 1
      pal  <- colorNumeric(c('#eaf7fb', rd_farg[['bla_mork']]), domain = c(0, sqrt(maxv)))
      fyll <- pal(sqrt(vals))
      legend_pal  <- pal
      legend_vals <- c(0, sqrt(maxv))
      legend_fmt  <- labelFormat(big.mark = ' ', transform = function(x) round(x^2))
    }

    etikett <- sprintf(
      paste0('<strong>%s</strong>',
             '<br>Inflyttning till %s härifrån: %s',
             '<br>Utflyttning från %s hit: %s',
             '<br>Flyttnetto för %s: %s'),
      geo_joined$visningsnamn,
      namn_vald, maska_tal(geo_joined$Inflyttning),
      namn_vald, maska_tal(geo_joined$Utflyttning),
      namn_vald, maska_tal(geo_joined$Flyttnetto, visa_plus = TRUE)
    ) %>% lapply(htmltools::HTML)

    proxy <- leafletProxy(karta_id) %>%
      clearGroup('flyttdata') %>%
      clearGroup('overlagg') %>%
      removeControl('teckenforklaring') %>%
      addPolygons(data = geo_joined, group = 'flyttdata',
                  fillColor = fyll, fillOpacity = 0.85,
                  color = '#ffffff', weight = 0.5,
                  label = etikett,
                  highlightOptions = highlightOptions(
                    weight = 1.5, color = rd_farg[['gra_mork']], bringToFront = TRUE)) %>%
      addLegend(layerId = 'teckenforklaring', position = 'bottomright',
                pal = legend_pal, values = legend_vals,
                title = input$rel_typ, labFormat = legend_fmt, opacity = 0.85)

    if (markera_vald) {
      # Vid "Dalarna" (kod 20) används länspolygonen (lan_sf) för konturen så
      # att bara YTTERGRÄNSEN mot omvärlden ritas tjock - inte varje enskild
      # kommungräns inuti länet.
      vald_geo <- if (input$rel_kommun == '20') {
        filter(lan_sf, lankod == '20')
      } else {
        filter(kommuner_sf, kommunkod == input$rel_kommun)
      }
      proxy %>%
        addPolygons(data = lan_sf, group = 'overlagg', fill = FALSE,
                    color = rd_farg[['gra']], weight = 0.8) %>%
        addPolygons(data = vald_geo,
                    group = 'overlagg', fill = FALSE,
                    color = rd_farg[['gra_mork']], weight = 2.5)
    }
    invisible(NULL)
  }

  observe({
    df <- flyttrel_urval()
    req(nrow(df) > 0)
    geo <- kommuner_sf %>%
      left_join(df, by = c('kommunkod' = 'relationskommun')) %>%
      mutate(across(c(Inflyttning, Utflyttning, Flyttnetto), ~replace_na(., 0)),
             visningsnamn = kommunnamn)
    uppdatera_flyttkarta('karta_flyttrel_kommun', geo, markera_vald = TRUE)
  })

  observe({
    df <- flyttrel_lan()
    req(nrow(df) > 0)
    geo <- lan_sf %>%
      left_join(df, by = 'lankod') %>%
      mutate(across(c(Inflyttning, Utflyttning, Flyttnetto), ~replace_na(., 0)),
             visningsnamn = lannamn)
    uppdatera_flyttkarta('karta_flyttrel_lan', geo, markera_vald = FALSE)
  })

  output$tab_flyttrel <- renderDT({
    df <- flyttrel_urval()
    validate(need(nrow(df) > 0, 'Ingen data för valt urval.'))

    sma   <- df %>% filter(Inflyttning < 3, Utflyttning < 3)
    stora <- df %>%
      filter(!(Inflyttning < 3 & Utflyttning < 3)) %>%
      arrange(desc(Inflyttning + Utflyttning))

    tabell <- stora %>%
      transmute(Kommun      = relationskommun_namn,
                Inflyttning = maska_tal(Inflyttning),
                Utflyttning = maska_tal(Utflyttning),
                Flyttnetto  = maska_tal(Flyttnetto, visa_plus = TRUE))

    if (nrow(sma) > 0) {
      tabell <- bind_rows(
        tabell,
        tibble(Kommun      = paste0('Övriga kommuner (', nrow(sma),
                                    ' st med färre än 3 flyttar vardera)'),
               Inflyttning = fmt(sum(sma$Inflyttning)),
               Utflyttning = fmt(sum(sma$Utflyttning)),
               Flyttnetto  = maska_tal(sum(sma$Flyttnetto), visa_plus = TRUE))
      )
    }

    datatable(tabell, rownames = FALSE,
              options = list(pageLength = 12, dom = 'tip', ordering = FALSE))
  })

  # ==== Flik 5: In- och utvandring ===========================================

  output$fig_utrikes <- renderGirafe({
    fig_par_netto(invandring, utvandring,
                  'Invandring', 'Utvandring', 'Utrikes flyttnetto')
  })

  output$fig_utrikes_alder <- renderGirafe({
    fig_netto_alder(invandring, utvandring)
  })

  # ==== Flik 6: Födelseland ==================================================

  output$fig_fodelseland_tid <- renderGirafe({
    bas <- bef_fodelseland %>%
      filter(regionkod == input$region, ar %in% ar_span(),
             !ar_totalrad(fodelseregion)) %>%
      filtrera_kon(input$kon)
    validate(need(nrow(bas) > 0, 'Ingen data för valt urval.'))

    befolkning_tot <- bas %>%
      group_by(ar) %>%
      summarise(tot = sum(varde, na.rm = TRUE), .groups = 'drop')

    utrikes <- bas %>% filter(str_to_lower(fodelseregion) != 'sverige')
    validate(need(nrow(utrikes) > 0, 'Ingen data om utrikes födda för valt urval.'))

    # De 7 största födelseländerna det senaste året; resten samlas i "Övriga".
    # Datasetets egen "övriga"-kategori utesluts ur topplistan och slås alltid
    # ihop med vår grupp så att det inte blir två övriga-staplar.
    topp <- utrikes %>%
      filter(!ar_ovrigrad(fodelseregion)) %>%
      filter(ar == max(ar)) %>%
      group_by(fodelseregion) %>%
      summarise(v = sum(varde, na.rm = TRUE), .groups = 'drop') %>%
      slice_max(v, n = 7) %>%
      pull(fodelseregion)

    df <- utrikes %>%
      mutate(grupp = if_else(fodelseregion %in% topp & !ar_ovrigrad(fodelseregion),
                             fodelseregion, 'Övriga födelseländer')) %>%
      group_by(ar, grupp) %>%
      summarise(varde = sum(varde, na.rm = TRUE), .groups = 'drop') %>%
      left_join(befolkning_tot, by = 'ar') %>%
      mutate(andel = varde / tot,
             tooltip = paste0(grupp, ' ', ar,
                              '<br>Antal: ', fmt(varde),
                              '<br>Andel av befolkningen: ', fmt(100 * andel, 1), ' %'))

    nivaer <- df %>%
      group_by(grupp) %>%
      summarise(tot = sum(varde), .groups = 'drop') %>%
      arrange(grupp == 'Övriga födelseländer', desc(tot)) %>%   # Övriga sist
      pull(grupp)
    df <- df %>% mutate(grupp = factor(grupp, levels = nivaer))

    pal <- setNames(
      c(rep(unname(rd_farg[c('primary', 'bla_klar', 'bla_mork', 'bla_ljus')]),
            length.out = length(nivaer) - 1),
        '#c9ced3'),                                              # Övriga = grå
      nivaer
    )

    visa_andel <- input$fodelseland_matt == 'Andel'

    p <- ggplot(df, aes(ar, if (visa_andel) andel else varde, fill = grupp)) +
      geom_col_interactive(aes(tooltip = tooltip, data_id = paste(grupp, ar)),
                           position = 'stack') +
      scale_fill_manual(values = pal) +
      scale_y_continuous(labels = if (visa_andel) {
        function(x) paste0(fmt(100 * x, 1), ' %')
      } else fmt) +
      scale_x_continuous(breaks = scales::pretty_breaks()) +
      labs(x = NULL,
           y = if (visa_andel) 'Andel av hela befolkningen' else 'Antal personer',
           caption = kalla_scb) +
      theme_rd()

    skapa_girafe(p, hojd = 4.8)
  })

  fodelseland_ar <- reactive({
    ar_i_span <- bef_fodelseland$ar[bef_fodelseland$ar %in% ar_span()]
    validate(need(length(ar_i_span) > 0, 'Ingen data i valt årsintervall.'))
    max(ar_i_span, na.rm = TRUE)
  })

  output$rubrik_fodelseland_jmf <- renderText({
    paste0('Andel utrikes födda per kommun ', fodelseland_ar())
  })

  output$fig_fodelseland_jmf <- renderGirafe({
    df <- bef_fodelseland %>%
      filter(ar == fodelseland_ar(), !ar_totalrad(fodelseregion)) %>%
      filtrera_kon(input$kon) %>%
      group_by(regionkod, region) %>%
      summarise(
        tot     = sum(varde, na.rm = TRUE),
        utrikes = sum(varde[str_to_lower(fodelseregion) != 'sverige'], na.rm = TRUE),
        .groups = 'drop') %>%
      filter(tot > 0) %>%
      # Dalarnas län och Riket behåller alltid samma färg; vald kommun (om det
      # inte redan är Dalarna/Riket som är valt) får en egen färg; övriga är grå.
      mutate(andel = utrikes / tot,
             grupp = case_when(
               regionkod == '20'          ~ 'Dalarnas län',
               regionkod == '00'          ~ 'Riket',
               regionkod == input$region  ~ 'Vald kommun',
               TRUE                       ~ 'Övriga'),
             region = reorder(region, andel),
             tooltip = paste0(region,
                              '<br>Andel utrikes födda: ', fmt(100 * andel, 1), ' %',
                              '<br>Antal utrikes födda: ', fmt(utrikes),
                              '<br>Folkmängd: ', fmt(tot)))
    validate(need(nrow(df) > 0, 'Ingen data för valt urval.'))
    # OBS: om Riket ("00") saknas i df beror det på att bef_fodelseland inte
    # innehåller någon rad med regionkod "00" för det här året - kontrollera
    # koden för riket i källtabellen (se global.R:s hamta_scb-filter).

    p <- ggplot(df, aes(x = andel, y = region, fill = grupp)) +
      geom_col_interactive(aes(tooltip = tooltip, data_id = region),
                           orientation = 'y', width = 0.75) +
      scale_fill_manual(values = farg_fodelseland_jmf, name = NULL) +
      scale_x_continuous(labels = function(x) paste0(fmt(100 * x), ' %'),
                         expand = expansion(mult = c(0, 0.05))) +
      labs(x = 'Andel utrikes födda', y = NULL, caption = kalla_scb) +
      theme_rd()

    skapa_girafe(p, hojd = 5.4)
  })

  output$rubrik_fodelseland_tabell <- renderText({
    paste0('Födelseländer - ', regionnamn(), ' ', fodelseland_ar())
  })

  output$tab_fodelseland <- renderDT({
    df <- bef_fodelseland %>%
      filter(regionkod == input$region, ar == fodelseland_ar(),
             !ar_totalrad(fodelseregion)) %>%
      filtrera_kon(input$kon) %>%
      group_by(fodelseregion) %>%
      summarise(antal = sum(varde, na.rm = TRUE), .groups = 'drop') %>%
      mutate(andel = 100 * antal / sum(antal)) %>%
      arrange(desc(antal)) %>%
      transmute(`Födelseland` = fodelseregion,
                Antal         = antal,
                `Andel (%)`   = andel)
    validate(need(nrow(df) > 0, 'Ingen data för valt urval.'))

    datatable(df, rownames = FALSE,
              options = list(pageLength = 15, dom = 'ftip')) %>%
      formatRound('Antal', digits = 0, mark = ' ') %>%
      formatRound('Andel (%)', digits = 1, mark = ' ', dec.mark = ',')
  })

  # ==== Flik 7: Födda, döda & fruktsamhet ====================================

  output$fig_fodda_doda <- renderGirafe({
    # OBS: födda saknar kön och visar alltid samtliga - vid valt kön blir
    # nettot därför inte könsuppdelat
    fig_par_netto(fodda, doda, 'Födda', 'Döda', 'Födelsenetto')
  })

  output$fig_fruktsamhet <- renderGirafe({
    visa_regioner <- unique(c(input$region, '00'))
    df <- tfr_data %>%
      filter(regionkod %in% visa_regioner, ar %in% ar_span()) %>%
      mutate(tooltip = paste0(region, ' ', ar,
                              '<br>Summerad fruktsamhet: ', fmt(tfr, 2)))
    validate(need(nrow(df) > 0, 'Ingen data för valt urval.'))

    p <- ggplot(df, aes(ar, tfr, color = region)) +
      geom_line(linewidth = 1) +
      geom_point_interactive(aes(tooltip = tooltip, data_id = paste(region, ar)),
                             size = 1.8) +
      scale_color_manual(values = unname(rd_farg[c('primary', 'gra_mork')])) +
      scale_y_continuous(labels = function(x) fmt(x, 1)) +
      scale_x_continuous(breaks = scales::pretty_breaks()) +
      labs(x = NULL, y = 'Barn per kvinna', caption = kalla_scb) +
      theme_rd()

    skapa_girafe(p, hojd = 4.4)
  })

  # ==== Flik 9: Prognos vs. utfall ============================================

  output$fig_prognos <- renderGirafe({
    utfall <- summera_ar(totfolkmangd, input$kon) %>%
      filter(regionkod == input$region, ar >= input$ar_intervall[1])
    prog <- prognos_summerad() %>%
      filter(ar >= input$ar_intervall[1])
    validate(need(nrow(prog) > 0, 'Ingen prognosdata för vald region.'))

    prognosnamn <- sort(unique(prog$prognos))
    pal <- c(
      setNames(rep(unname(rd_farg[c('primary', 'bla_klar', 'bla_mork', 'bla_ljus')]),
                   length.out = length(prognosnamn)),
               prognosnamn),
      Utfall = rd_farg[['gra_mork']]
    )

    p <- ggplot() +
      geom_line(data = utfall, aes(ar, varde, color = 'Utfall', group = 1),
                linewidth = 1.2) +
      geom_point_interactive(
        data = utfall,
        aes(ar, varde, color = 'Utfall',
            tooltip = paste0('Utfall ', ar, ': ', fmt(varde)),
            data_id = paste('utfall', ar)),
        size = 1.6) +
      geom_line(data = prog, aes(ar, varde, color = prognos, group = prognos),
                linetype = '42', linewidth = 0.9) +
      geom_point_interactive(
        data = prog,
        aes(ar, varde, color = prognos,
            tooltip = paste0(prognos, ', ', ar, ': ', fmt(varde)),
            data_id = paste(prognos, ar)),
        size = 1.4) +
      scale_color_manual(values = pal) +
      scale_y_continuous(labels = fmt) +
      scale_x_continuous(breaks = scales::pretty_breaks()) +
      labs(x = NULL, y = 'Folkmängd', caption = kalla_bada) +
      theme_rd()

    skapa_girafe(p, hojd = 4.8)
  })

  output$fig_avvikelse <- renderGirafe({
    utfall <- summera_ar(totfolkmangd, input$kon) %>%
      filter(regionkod == input$region) %>%
      select(ar, utfall = varde)

    df <- prognos_summerad() %>%
      inner_join(utfall, by = 'ar') %>%
      # Avvikelse = utfall minus prognos: positivt (över nollstrecket) = utfallet
      # blev högre än prognosen, negativt (under) = utfallet blev lägre.
      mutate(avvikelse = utfall - varde,
             tooltip = paste0(prognos, ', ', ar,
                              '<br>Avvikelse: ',
                              if_else(avvikelse >= 0, '+', '\u2212'), fmt(abs(avvikelse)),
                              '<br>Prognos: ', fmt(varde),
                              '<br>Utfall: ', fmt(utfall)))
    validate(need(nrow(df) > 0,
                  'Inga år där både prognos och utfall finns för valda prognosår.'))

    pal <- setNames(rep(unname(rd_farg[c('primary', 'bla_klar', 'bla_mork', 'bla_ljus')]),
                        length.out = n_distinct(df$prognos)),
                    sort(unique(df$prognos)))

    p <- ggplot(df, aes(ar, avvikelse, color = prognos)) +
      geom_hline(yintercept = 0, color = rd_farg[['gra_mork']], linewidth = 0.4) +
      geom_line(linewidth = 1) +
      geom_point_interactive(aes(tooltip = tooltip, data_id = paste(prognos, ar)),
                             size = 1.8) +
      scale_color_manual(values = pal) +
      scale_y_continuous(labels = fmt) +
      scale_x_continuous(breaks = sort(unique(df$ar)), labels = function(x) as.character(as.integer(x))) +
      labs(x = NULL, y = 'Utfall minus prognos', caption = kalla_bada) +
      theme_rd()

    skapa_girafe(p, hojd = 4.2)
  })

  output$rubrik_avvikelse_alder <- renderText({
    paste0('Prognosavvikelse per åldersklass - ', regionnamn(),
           if (!is.null(input$avvikelse_ar)) paste0(' ', input$avvikelse_ar) else '')
  })

  output$fig_avvikelse_alder <- renderGirafe({
    validate(need(length(avvikelse_ar_val) > 0,
                  'Det finns ännu inga år med både prognos och utfall i databasen.'))
    req(input$valda_prognoser, input$avvikelse_ar)
    valt_ar <- as.integer(input$avvikelse_ar)

    utfall_alder <- totfolkmangd %>%
      filter(regionkod == input$region, ar == valt_ar, !ar_totalrad(alder)) %>%
      filtrera_kon(input$kon) %>%
      mutate(aldersklass = gor_aldersklass(parse_alder(alder))) %>%
      group_by(aldersklass) %>%
      summarise(utfall = sum(varde, na.rm = TRUE), .groups = 'drop')

    prog_alder <- prognos_utfall %>%
      filter(regionkod == input$region, ar == valt_ar,
             prognos_ar %in% as.integer(input$valda_prognoser),
             !ar_totalrad(alder)) %>%
      filtrera_kon(input$kon) %>%
      mutate(aldersklass = gor_aldersklass(parse_alder(alder))) %>%
      group_by(prognos_ar, aldersklass) %>%
      summarise(prognos_varde = sum(varde, na.rm = TRUE), .groups = 'drop') %>%
      mutate(prognos = paste('Prognos', prognos_ar))

    df <- prog_alder %>%
      inner_join(utfall_alder, by = 'aldersklass') %>%
      # Samma konvention som fig_avvikelse: utfall minus prognos.
      mutate(avvikelse = utfall - prognos_varde,
             tooltip = paste0(prognos, ', ', aldersklass, ' år',
                              '<br>Avvikelse: ',
                              if_else(avvikelse >= 0, '+', '\u2212'), fmt(abs(avvikelse)),
                              '<br>Prognos: ', fmt(prognos_varde),
                              '<br>Utfall: ', fmt(utfall)))
    validate(need(nrow(df) > 0,
                  'Ingen prognosdata för valt utfallsår och valda prognosår.'))

    pal <- setNames(rep(unname(rd_farg[c('primary', 'bla_klar', 'bla_mork', 'bla_ljus')]),
                        length.out = n_distinct(df$prognos)),
                    sort(unique(df$prognos)))

    p <- ggplot(df, aes(aldersklass, avvikelse, fill = prognos)) +
      geom_col_interactive(aes(tooltip = tooltip, data_id = paste(prognos, aldersklass)),
                           position = position_dodge(preserve = 'single'),
                           width = 0.75) +
      geom_hline(yintercept = 0, color = rd_farg[['gra_mork']], linewidth = 0.3) +
      scale_fill_manual(values = pal) +
      scale_y_continuous(labels = fmt) +
      labs(x = 'Åldersklass', y = 'Utfall minus prognos', caption = kalla_bada) +
      theme_rd()

    skapa_girafe(p, hojd = 4.6)
  })

  # ==== Flik 8: Prognos (ny flik) =============================================

  output$rubrik_prognos_kommuner <- renderText({
    paste0('Procentuell förändring per kommun, ', ar_max, '\u2013', ar_max + input$prognos_ar_framat)
  })

  # Stapeldiagram: alla Dalakommuner + Dalarnas län, procentuell förändring
  # mellan senaste utfallsåret (ar_max) och (ar_max + antal år framåt), enligt
  # senaste prognosomgången. Alltid "Totalt" (ej uppdelat på kön) och oberoende
  # av huvudfiltrets valda region - visar hela länet på en gång.
  output$fig_prognos_kommuner <- renderGirafe({
    req(input$prognos_ar_framat)
    n_ar <- input$prognos_ar_framat
    malar <- ar_max + n_ar
    senaste_prognosar <- max(prognosar_val)

    bas <- summera_ar(totfolkmangd, 'Totalt') %>%
      filter(ar == ar_max) %>%
      select(regionkod, region, bas = varde)

    prog <- prognos_utfall %>%
      filter(prognos_ar == senaste_prognosar, ar == malar, !ar_totalrad(alder)) %>%
      filtrera_kon('Totalt') %>%
      group_by(regionkod, region) %>%
      summarise(varde = sum(varde, na.rm = TRUE), .groups = 'drop')

    df <- bas %>%
      inner_join(prog, by = c('regionkod', 'region')) %>%
      filter(regionkod == '20' | nchar(regionkod) == 4) %>%   # Dalarnas län + kommuner, ej riket
      mutate(forandring = 100 * (varde / bas - 1),
             region  = reorder(region, forandring),
             lan_rad = regionkod == '20',
             tooltip = paste0(region, '<br>Förändring ', ar_max, '\u2013', malar, ': ',
                              if_else(forandring >= 0, '+', '\u2212'), fmt(abs(forandring), 1), ' %'))
    validate(need(nrow(df) > 0,
                  paste0('Ingen prognosdata (prognosår ', senaste_prognosar, ') för år ', malar, '.')))

    p <- ggplot(df, aes(x = forandring, y = region, fill = lan_rad)) +
      geom_col_interactive(aes(tooltip = tooltip, data_id = region), width = 0.75) +
      geom_vline(xintercept = 0, color = rd_farg[['gra_mork']], linewidth = 0.3) +
      scale_fill_manual(values = c(`TRUE` = rd_farg[['bla_mork']], `FALSE` = rd_farg[['primary']]),
                        guide = 'none') +
      scale_x_continuous(labels = function(x) paste0(fmt(x, 1), ' %')) +
      labs(x = paste0('Procentuell förändring, ', ar_max, '\u2013', malar), y = NULL,
           caption = kalla_bada) +
      theme_rd()

    skapa_girafe(p, hojd = 6.2)
  })

  # Åldersfilter för fliken: antingen en fast grupp (prognos_aldersgrupper) eller,
  # om "Skapa egen åldersgrupp" är ikryssad, det fritt valda min-max-intervallet.
  prognos_alderspann <- reactive({
    if (isTRUE(input$prognos_egen_aktiv) && !is.null(input$prognos_egen_alder)) {
      input$prognos_egen_alder
    } else {
      req(input$prognos_aldersgrupp)
      prognos_aldersgrupper[[input$prognos_aldersgrupp]]
    }
  })

  # Grå ur/aktivera "Åldersgrupper"-listrutan beroende på om "Skapa egen
  # åldersgrupp" är ikryssad eller inte.
  observeEvent(input$prognos_egen_aktiv, {
    if (isTRUE(input$prognos_egen_aktiv)) {
      shinyjs::disable('prognos_aldersgrupp')
    } else {
      shinyjs::enable('prognos_aldersgrupp')
    }
  }, ignoreNULL = FALSE)

  prognos_alder_etikett <- reactive({
    if (isTRUE(input$prognos_egen_aktiv) && !is.null(input$prognos_egen_alder)) {
      paste0(input$prognos_egen_alder[1], '\u2013', input$prognos_egen_alder[2], ' år')
    } else {
      input$prognos_aldersgrupp
    }
  })

  # ---- Länkbar vy: adressfältet speglar urvalet på Prognos-fliken ----------
  # Samma mönster som i t.ex. appen "shb": frågesträngen hålls synkad med
  # aktuellt urval (region, kön, mått, åldersgrupp) så länken går att kopiera
  # och dela. Öppnas länken igen läses samma parametrar tillbaka vid start.
  lank <- isolate(parseQueryString(session$clientData$url_search))
  if (identical(lank$flik, 'Prognos')) {
    updateTabsetPanel(session, 'flikar', selected = 'Prognos')
    if (!is.null(lank$region) && lank$region %in% regionval) {
      updateSelectizeInput(session, 'region', selected = lank$region)
    }
    if (!is.null(lank$kon) && lank$kon %in% c('Totalt', 'Kvinnor', 'Män')) {
      updateRadioButtons(session, 'kon', selected = lank$kon)
    }
    if (!is.null(lank$matt) && lank$matt %in% c('Antal', 'Procent')) {
      updateRadioButtons(session, 'prognos_senaste_matt', selected = lank$matt)
    }
    egen_alder <- suppressWarnings(as.integer(strsplit(if (!is.null(lank$egen_alder)) lank$egen_alder else '',
                                                        '-', fixed = TRUE)[[1]]))
    if (identical(lank$egen, '1') && length(egen_alder) == 2 && !anyNA(egen_alder)) {
      updateCheckboxInput(session, 'prognos_egen_aktiv', value = TRUE)
      updateSliderInput(session, 'prognos_egen_alder', value = egen_alder)
    } else if (!is.null(lank$aldersgrupp) && lank$aldersgrupp %in% names(prognos_aldersgrupper)) {
      updateSelectInput(session, 'prognos_aldersgrupp', selected = lank$aldersgrupp)
    }
    # Skickas i en EGEN flush, efter att flikbytet ovan redan levererats till
    # webbläsaren - annars kan de hamna i samma omgång och kortet vara dolt
    # (display: none) när pollningen i rd_scrolla_till (ui.R) hinner börja.
    session$onFlushed(function() {
      session$sendCustomMessage('rd_scrolla_till', list(kort_id = 'prognos_senaste_card'))
    }, once = TRUE)
  }

  observe({
    if (!identical(input$flikar, 'Prognos')) {
      updateQueryString('?', mode = 'replace')
      return()
    }
    fraga <- paste0(
      '?flik=Prognos',
      '&region=', URLencode(input$region, reserved = TRUE),
      if (!identical(input$kon, 'Totalt')) paste0('&kon=', URLencode(input$kon, reserved = TRUE)),
      if (!identical(input$prognos_senaste_matt, 'Antal')) paste0('&matt=', input$prognos_senaste_matt),
      if (isTRUE(input$prognos_egen_aktiv) && !is.null(input$prognos_egen_alder)) {
        paste0('&egen=1&egen_alder=', input$prognos_egen_alder[1], '-', input$prognos_egen_alder[2])
      } else if (!identical(input$prognos_aldersgrupp, 'Alla åldrar')) {
        paste0('&aldersgrupp=', URLencode(input$prognos_aldersgrupp, reserved = TRUE))
      }
    )
    updateQueryString(fraga, mode = 'replace')
  })

  output$rubrik_prognos_senaste <- renderText({
    paste0('Befolkningsutvecklingen enligt den senaste befolkningsprognosen - ', regionnamn(),
           ' (', prognos_alder_etikett(), ')')
  })

  # Data avgränsad på valt åldersspann, summerad per år
  prognos_data_alder <- function(df) {
    span <- prognos_alderspann()
    df %>%
      filter(regionkod == input$region, !ar_totalrad(alder)) %>%
      mutate(alder_num = parse_alder(alder)) %>%
      filter(alder_num >= span[1], alder_num <= span[2]) %>%
      filtrera_kon(input$kon) %>%
      group_by(ar) %>%
      summarise(varde = sum(varde, na.rm = TRUE), .groups = 'drop')
  }

  # Grunddata bakom "fig_prognos_senaste": utfall + senaste prognosen för
  # valt region/åldersspann/kön, en rad per år x typ ("Utfall"/"Prognos
  # <år>"). Delas mellan diagrammet och nedladdningsknappen så de aldrig kan
  # gå isär.
  prognos_senaste_grunddata <- reactive({
    utfall <- prognos_data_alder(totfolkmangd)
    validate(need(nrow(utfall) > 0, 'Ingen data för valt urval.'))
    ar_sista <- max(utfall$ar)

    senaste_prognosar <- max(prognosar_val)
    prog <- prognos_utfall %>%
      filter(regionkod == input$region, prognos_ar == senaste_prognosar,
             !ar_totalrad(alder), ar >= ar_sista) %>%
      mutate(alder_num = parse_alder(alder)) %>%
      { span <- prognos_alderspann(); filter(., alder_num >= span[1], alder_num <= span[2]) } %>%
      filtrera_kon(input$kon) %>%
      group_by(ar) %>%
      summarise(varde = sum(varde, na.rm = TRUE), .groups = 'drop')
    validate(need(nrow(prog) > 0,
                  paste0('Ingen prognosdata (prognosår ', senaste_prognosar, ') för valt urval.')))

    bind_rows(
      utfall %>% mutate(typ = 'Utfall'),
      prog   %>% mutate(typ = paste('Prognos', senaste_prognosar))
    )
  })

  output$fig_prognos_senaste <- renderGirafe({
    grund <- prognos_senaste_grunddata()
    utfall <- grund %>% filter(typ == 'Utfall')
    prog   <- grund %>% filter(typ != 'Utfall')
    senaste_prognosar <- max(prognosar_val)
    ar_sista  <- max(utfall$ar)
    bas_varde <- utfall$varde[utfall$ar == ar_sista]

    # "Procent" visar förändring i procent sedan senaste utfallsåret (0 % =
    # ar_sista) istället för folkmängd i antal.
    visa_procent <- identical(input$prognos_senaste_matt, 'Procent')
    if (visa_procent) {
      utfall <- utfall %>% mutate(visat = 100 * (varde / bas_varde - 1))
      prog   <- prog   %>% mutate(visat = 100 * (varde / bas_varde - 1))
      ytitel <- paste0('Procentuell förändring sedan ', ar_sista)
      fmt_y  <- function(x) paste0(fmt(x, 1), ' %')
    } else {
      utfall <- utfall %>% mutate(visat = varde)
      prog   <- prog   %>% mutate(visat = varde)
      ytitel <- 'Folkmängd'
      fmt_y  <- fmt
    }

    p <- ggplot() +
      (if (visa_procent) geom_hline(yintercept = 0, color = rd_farg[['gra']], linewidth = 0.4)) +
      geom_line(data = utfall, aes(ar, visat, color = 'Utfall', group = 1), linewidth = 1.2) +
      geom_point_interactive(
        data = utfall,
        aes(ar, visat, color = 'Utfall',
            tooltip = paste0('Utfall år ', ar, ': ', fmt_y(visat)), data_id = paste('utfall', ar)),
        size = 1.6) +
      geom_line(data = prog, aes(ar, visat, color = paste('Prognos', senaste_prognosar), group = 1),
                linetype = '42', linewidth = 1) +
      geom_point_interactive(
        data = prog,
        aes(ar, visat, color = paste('Prognos', senaste_prognosar),
            tooltip = paste0('Prognos ', senaste_prognosar, ', år ', ar, ': ', fmt_y(visat)),
            data_id = paste('prognos', ar)),
        size = 1.6) +
      scale_color_manual(values = setNames(
        unname(rd_farg[c('gra_mork', 'primary')]),
        c('Utfall', paste('Prognos', senaste_prognosar)))) +
      scale_y_continuous(labels = fmt_y) +
      scale_x_continuous(breaks = scales::pretty_breaks()) +
      labs(x = NULL, y = ytitel, caption = kalla_bada) +
      theme_rd()

    skapa_girafe(p, hojd = 4.6)
  })

  # Nedladdning av exakt den data som ligger bakom diagrammet ovan. Alltid i
  # antal (Folkmängd), oavsett om diagrammet just då visar "Procent" - det är
  # bara en visningstransform av samma grunddata.
  output$prognos_senaste_download <- downloadHandler(
    filename = function() {
      paste0('befolkningsprognos_', sanera_filnamn(prognos_alder_etikett()), '_',
             sanera_filnamn(regionnamn()), '_', Sys.Date(), '.xlsx')
    },
    content = function(file) {
      # "Totalt" är etiketten på radioknappen i sidopanelen, men i en
      # fristående exportfil är "Båda könen" tydligare utan den kontexten.
      kon_text <- c('Totalt' = 'Båda könen', 'Kvinnor' = 'Kvinnor', 'Män' = 'Män')[[input$kon]]

      df <- prognos_senaste_grunddata() %>%
        # Utfall före Prognos det år de möts, i stället för alfabetisk ordning.
        mutate(typ = factor(typ, levels = c('Utfall', setdiff(unique(typ), 'Utfall')))) %>%
        arrange(ar, typ) %>%
        transmute(
          Regionkod   = input$region,
          Region      = regionnamn(),
          År          = ar,
          Typ         = as.character(typ),
          Åldersgrupp = prognos_alder_etikett(),
          Kön         = kon_text,
          Folkmängd   = varde
        )

      # writexl saknar stöd för kolumnbredd - openxlsx används här istället
      # (redan i bruk i t.ex. befolkningsprognos_skapa) för att få rubriker i
      # fetstil och kolumner som är breda nog för både rubrik och värden.
      wb <- openxlsx::createWorkbook()
      openxlsx::addWorksheet(wb, 'Data')
      openxlsx::writeData(wb, 'Data', df,
                          headerStyle = openxlsx::createStyle(textDecoration = 'bold'))
      openxlsx::setColWidths(wb, 'Data', cols = seq_len(ncol(df)), widths = 'auto')
      openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
    }
  )

  # ==== Flik: Månadsuppföljning ===============================================
  # Metod: för varje tidigare komplett år räknas hur stor ANDEL av helårets
  # förändring som skett t.o.m. varje månad (ackumulerat sedan föregående
  # årsskifte, delat på hela årets förändring). Medianen av dessa andelar
  # (de senaste `manad_historik_ar` åren) är "det typiska mönstret". Det
  # mönstret multipliceras sedan med UPPFÖLJNINGSÅRETS prognostiserade
  # helårsförändring för att få en förväntad bana månad för månad - som då
  # täcker alla 12 månader oavsett hur få av dem som faktiskt rapporterats än.

  signerad_axel <- function(x) paste0(ifelse(x < 0, '−', ifelse(x > 0, '+', '')), fmt(abs(x)))

  # Folkmängd per år x månad för valt region/kön/åldersgrupp. Använder SCB:s
  # egen färdiga totalrad för kön där den finns (TAB6471:s TotSa, fr.o.m.
  # 2025M01 - se ETL-skriptet för totfolkmangd_manad) istället för att
  # summera Män+Kvinnor själva, eftersom CKM-brus gör att de två inte alltid
  # stämmer exakt överens. För äldre perioder saknar SCB en sådan totalrad,
  # så där summeras Män+Kvinnor som tidigare (ingen CKM-brus i den perioden
  # ändå, så ingen precisionsförlust).
  manad_grunddata <- reactive({
    df <- totfolkmangd_manad %>%
      filter(regionkod == input$region, aldersgrupp == input$manad_aldersgrupp)

    if (input$kon != 'Totalt') {
      return(df %>%
               filtrera_kon(input$kon) %>%
               group_by(ar, manad_nr) %>%
               summarise(varde = sum(varde, na.rm = TRUE), .groups = 'drop'))
    }

    perioder_med_totalrad <- df %>% filter(ar_totalrad(kon)) %>% distinct(ar, manad_nr)

    bind_rows(
      df %>% filter(ar_totalrad(kon)),
      df %>% filtrera_kon('Totalt') %>% anti_join(perioder_med_totalrad, by = c('ar', 'manad_nr'))
    ) %>%
      group_by(ar, manad_nr) %>%
      summarise(varde = sum(varde, na.rm = TRUE), .groups = 'drop')
  })

  # Decembervärdet ett givet år - basen förändringen under NÄSTA år räknas
  # ifrån. NA om året saknas i underlaget.
  manad_bas <- function(grund, ar_vald) {
    varde <- grund$varde[grund$ar == ar_vald & grund$manad_nr == 12]
    if (length(varde) != 1) NA_real_ else varde
  }

  # Det typiska säsongsmönstret (andel av helårsförändringen, median + 25/75-
  # percentil) baserat på de senaste `manad_historik_ar` kompletta åren FÖRE
  # det valda uppföljningsåret.
  manad_typiskt_monster <- reactive({
    grund <- manad_grunddata()
    ar_vald <- as.integer(input$manad_ar)
    hist_ar <- (ar_vald - manad_historik_ar):(ar_vald - 1)
    hist_ar <- hist_ar[hist_ar %in% grund$ar & (hist_ar - 1) %in% grund$ar]
    validate(need(length(hist_ar) > 0,
                  'För få tidigare år med data för att räkna fram ett historiskt mönster.'))

    andelar <- purrr::map_dfr(hist_ar, function(y) {
      bas_y <- manad_bas(grund, y - 1)
      helar <- manad_bas(grund, y) - bas_y
      if (is.na(bas_y) || is.na(helar) || helar == 0) return(tibble())
      grund %>%
        filter(ar == y) %>%
        transmute(manad_nr, andel = (varde - bas_y) / helar)
    })
    validate(need(nrow(andelar) > 0,
                  'Kan inte räkna fram ett historiskt mönster (ingen förändring något av de senaste åren).'))

    andelar %>%
      group_by(manad_nr) %>%
      summarise(andel_typisk = median(andel, na.rm = TRUE),
                andel_lag    = quantile(andel, 0.25, na.rm = TRUE, names = FALSE),
                andel_hog    = quantile(andel, 0.75, na.rm = TRUE, names = FALSE),
                .groups = 'drop') %>%
      tidyr::complete(manad_nr = 1:12)
  })

  # Prognostiserad helårsförändring för uppföljningsåret (senaste prognosen),
  # räknat från decemberutfallet föregående år - samma åldersspann/kön-logik
  # som Prognos-fliken, men här mot totfolkmangd_manad:s egen bas.
  manad_prognos_forandring <- reactive({
    grund <- manad_grunddata()
    ar_vald <- as.integer(input$manad_ar)
    bas <- manad_bas(grund, ar_vald - 1)
    validate(need(!is.na(bas),
                  paste0('Saknar decemberutfall för ', ar_vald - 1, ' - kan inte räkna fram en bas.')))

    span <- prognos_aldersgrupper[[input$manad_aldersgrupp]]
    senaste_prognosar <- max(prognosar_val)
    prog <- prognos_utfall %>%
      filter(regionkod == input$region, prognos_ar == senaste_prognosar, ar == ar_vald,
             !ar_totalrad(alder)) %>%
      mutate(alder_num = parse_alder(alder)) %>%
      filter(alder_num >= span[1], alder_num <= span[2]) %>%
      filtrera_kon(input$kon) %>%
      summarise(varde = sum(varde, na.rm = TRUE)) %>%
      pull(varde)
    validate(need(length(prog) > 0 && !is.na(prog),
                  paste0('Ingen prognosdata (prognosår ', senaste_prognosar, ') för valt urval.')))

    list(bas = bas, forandring = prog - bas, prognosar = senaste_prognosar)
  })

  # En rad per månad (1-12): faktisk förändring sedan årsskiftet (NA för
  # månader som inte rapporterats än), förväntad förändring enligt prognosens
  # säsongsmönster, och det historiska spannet runt den förväntade.
  manad_uppfoljning <- reactive({
    grund <- manad_grunddata()
    ar_vald <- as.integer(input$manad_ar)
    monster <- manad_typiskt_monster()
    prog <- manad_prognos_forandring()

    faktiskt <- grund %>%
      filter(ar == ar_vald) %>%
      transmute(manad_nr, faktiskt = varde - prog$bas)

    df <- tibble(manad_nr = 1:12) %>%
      left_join(faktiskt, by = 'manad_nr') %>%
      left_join(monster, by = 'manad_nr') %>%
      mutate(forvantat  = prog$forandring * andel_typisk,
             spann_lag   = prog$forandring * pmin(andel_lag, andel_hog),
             spann_hog   = prog$forandring * pmax(andel_lag, andel_hog))

    # "Vid typisk fortsättning": en linje som fortsätter från utfallet
    # hittills genom att skala HELA det typiska mönstret så att det träffar
    # exakt vid senaste rapporterade månad, och sedan följa samma mönster
    # resten av året - oberoende av prognosens nivå, bara det som redan hänt
    # i år plus hur det historiskt sett ut. Kräver att den typiska andelen
    # vid senaste månaden inte ligger för nära noll (annars blir skalningen
    # instabil) - annars visas ingen sådan linje.
    senaste <- df %>% filter(!is.na(faktiskt)) %>% slice_max(manad_nr, n = 1, with_ties = FALSE)
    if (nrow(senaste) == 1 && !is.na(senaste$andel_typisk) && abs(senaste$andel_typisk) >= 0.05) {
      skala <- senaste$faktiskt / senaste$andel_typisk
      df <- df %>% mutate(nowcast = if_else(manad_nr >= senaste$manad_nr, skala * andel_typisk, NA_real_))
    } else {
      df <- df %>% mutate(nowcast = NA_real_)
    }
    df
  })

  # Senaste månaden i uppföljningsåret som faktiskt har rapporterats.
  manad_senaste_rapporterad <- reactive({
    manad_uppfoljning() %>%
      filter(!is.na(faktiskt)) %>%
      slice_max(manad_nr, n = 1, with_ties = FALSE)
  })

  output$rubrik_manad <- renderText({
    paste0('Månadsuppföljning ', input$manad_ar, ' - ', regionnamn(),
           ' (', input$manad_aldersgrupp, ')')
  })

  output$manad_kpi <- renderUI({
    senaste <- manad_senaste_rapporterad()
    validate(need(nrow(senaste) > 0, 'Ingen månadsdata för valt år/urval.'))
    prog <- manad_prognos_forandring()
    avvikelse <- senaste$faktiskt - senaste$forvantat
    nowcast_helar <- manad_uppfoljning()$nowcast[12]

    kpi <- function(rubrik, varde, undertext = NULL, klass = NULL) {
      div(class = 'rd-kpi',
          div(class = 'rd-kpi__label', rubrik),
          div(class = 'rd-kpi__value', varde),
          lapply(undertext, function(rad) div(class = paste('rd-kpi__delta', klass), rad)))
    }

    div(class = 'rd-kpi-row rd-kpi-row--4',
        kpi(paste0('Folkmängd, ', manad_lang[senaste$manad_nr], ' ', input$manad_ar),
            fmt(prog$bas + senaste$faktiskt)),
        kpi('Förändring sedan årsskiftet', signerad_axel(round(senaste$faktiskt)),
            paste0('historiskt: ', signerad_axel(round(senaste$forvantat)))),
        kpi(paste0('Avvikelse hittills i år (mot prognos ', prog$prognosar, ')'),
            signerad_axel(round(avvikelse)),
            'faktiskt minus förväntat',
            if (avvikelse >= 0) 'up' else 'down'),
        kpi('Bedömd förändring, helår',
            if (is.na(nowcast_helar)) '–' else signerad_axel(round(nowcast_helar)),
            c('vid historisk fortsättning resten av året',
              paste0('prognos ', prog$prognosar, ': ', signerad_axel(round(prog$forandring))))))
  })

  output$manad_varning <- renderUI({
    senaste <- manad_senaste_rapporterad()
    if (nrow(senaste) == 0) return(NULL)
    prog <- manad_prognos_forandring()

    ar_global    <- max(totfolkmangd_manad$ar)
    manad_global <- max(totfolkmangd_manad$manad_nr[totfolkmangd_manad$ar == ar_global])
    manader_sedan_senaste <- (ar_global - as.integer(input$manad_ar)) * 12 +
      (manad_global - senaste$manad_nr)

    meddelanden <- c(
      if (manader_sedan_senaste <= 1)
        'Den senaste månaden kan justeras när mer data kommit in (SCB:s preliminära statistik).',
      if (prog$bas < 3000)
        paste0('Litet invånarantal - enskilda månader kan variera mycket, tolka det ',
               'historiska mönstret med försiktighet.')
    )
    if (length(meddelanden) == 0) return(NULL)
    div(class = 'rd-info', HTML(paste0('<strong>Obs!</strong> ', paste(meddelanden, collapse = ' '))))
  })

  output$fig_manad <- renderGirafe({
    prog <- manad_prognos_forandring()
    df <- manad_uppfoljning() %>%
      mutate(namn = manad_kort[manad_nr],
             tooltip_typ = paste0(namn, ': historiskt ', signerad_axel(round(forvantat))),
             tooltip_fak = paste0(namn, ': faktiskt ', signerad_axel(round(faktiskt))),
             tooltip_now = paste0(namn, ': vid historisk fortsättning ', signerad_axel(round(nowcast))))

    p <- ggplot(df, aes(x = manad_nr)) +
      geom_hline(yintercept = 0, color = rd_farg[['gra']], linewidth = 0.4) +
      geom_hline(aes(yintercept = prog$forandring, color = 'Prognos, helår'),
                 linetype = 'dotted', linewidth = 0.7) +
      geom_ribbon(aes(ymin = spann_lag, ymax = spann_hog), fill = rd_farg[['bla_ljus']], alpha = 0.35) +
      geom_line(aes(y = forvantat, color = 'Historiskt mönster', group = 1),
                linetype = '42', linewidth = 1) +
      geom_point_interactive(
        aes(y = forvantat, color = 'Historiskt mönster', tooltip = tooltip_typ,
            data_id = paste('typiskt', manad_nr)), size = 1.4) +
      (if (any(!is.na(df$nowcast)))
        list(
          geom_line(data = filter(df, !is.na(nowcast)),
                    aes(y = nowcast, color = 'Vid historisk fortsättning', group = 1),
                    linetype = '13', linewidth = 1),
          geom_point_interactive(
            data = filter(df, !is.na(nowcast)),
            aes(y = nowcast, color = 'Vid historisk fortsättning', tooltip = tooltip_now,
                data_id = paste('nowcast', manad_nr)), size = 1.4))) +
      geom_line(data = filter(df, !is.na(faktiskt)),
                aes(y = faktiskt, color = 'Faktiskt utfall', group = 1), linewidth = 1.2) +
      geom_point_interactive(
        data = filter(df, !is.na(faktiskt)),
        aes(y = faktiskt, color = 'Faktiskt utfall', tooltip = tooltip_fak,
            data_id = paste('faktiskt', manad_nr)), size = 1.6) +
      scale_color_manual(breaks = c('Faktiskt utfall', 'Historiskt mönster',
                                     'Vid historisk fortsättning', 'Prognos, helår'),
                          values = setNames(
                            unname(rd_farg[c('primary', 'gra_mork', 'primary_dark', 'gra')]),
                            c('Faktiskt utfall', 'Historiskt mönster',
                              'Vid historisk fortsättning', 'Prognos, helår'))) +
      scale_x_continuous(breaks = 1:12, labels = manad_kort) +
      scale_y_continuous(labels = signerad_axel) +
      labs(x = NULL, y = 'Förändring sedan årsskiftet', caption = kalla_bada) +
      theme_rd()

    skapa_girafe(p, hojd = 4.6)
  })

  output$tabell_manad <- renderDT({
    df <- manad_uppfoljning() %>%
      transmute(
        'Månad'               = manad_lang[manad_nr],
        'Faktisk förändring'  = ifelse(is.na(faktiskt), '–', signerad_axel(round(faktiskt))),
        'Historisk förändring' = signerad_axel(round(forvantat)),
        'Avvikelse'           = ifelse(is.na(faktiskt), '–',
                                       signerad_axel(round(faktiskt - forvantat)))
      )
    datatable(df, rownames = FALSE, options = list(dom = 't', ordering = FALSE, paging = FALSE))
  })

  # Komponenterna bakom förändringen (födda, döda, flyttningar) för den
  # absolut senaste rapporterade månaden, jämfört med vad som är typiskt för
  # SAMMA kalendermånad historiskt (median över manad_historik_ar år).
  # Precis som manad_grunddata: använd SCB:s egen färdiga totalrad för kön
  # där den finns (fr.o.m. 2025M01 i båda vintage-tabellerna, se ETL-
  # skriptet för befolkningsforandringar_manad) istället för att summera
  # Män+Kvinnor själva. Fallback till summering för perioder utan totalrad
  # (t.ex. innan ETL-skriptet körts om första gången).
  manad_komponenter <- reactive({
    df <- befolkningsforandringar_manad %>%
      filter(regionkod == input$region, forandring %in% manad_komponent_val)

    grund <- if (input$kon != 'Totalt') {
      df %>%
        filtrera_kon(input$kon) %>%
        group_by(forandring, ar, manad_nr) %>%
        summarise(varde = sum(varde, na.rm = TRUE), .groups = 'drop')
    } else {
      perioder_med_totalrad <- df %>% filter(ar_totalrad(kon)) %>% distinct(ar, manad_nr)
      bind_rows(
        df %>% filter(ar_totalrad(kon)),
        df %>% filtrera_kon('Totalt') %>% anti_join(perioder_med_totalrad, by = c('ar', 'manad_nr'))
      ) %>%
        group_by(forandring, ar, manad_nr) %>%
        summarise(varde = sum(varde, na.rm = TRUE), .groups = 'drop')
    }
    validate(need(nrow(grund) > 0, 'Ingen data för valt urval.'))

    ar_sen    <- max(grund$ar)
    manad_sen <- max(grund$manad_nr[grund$ar == ar_sen])

    faktiskt <- grund %>%
      filter(ar == ar_sen, manad_nr == manad_sen) %>%
      select(forandring, faktiskt = varde)

    hist_ar <- (ar_sen - manad_historik_ar):(ar_sen - 1)
    typiskt <- grund %>%
      filter(ar %in% hist_ar, manad_nr == manad_sen) %>%
      group_by(forandring) %>%
      summarise(typiskt = median(varde, na.rm = TRUE), .groups = 'drop')

    tibble(forandring = manad_komponent_val, namn = names(manad_komponent_val)) %>%
      left_join(faktiskt, by = 'forandring') %>%
      left_join(typiskt, by = 'forandring') %>%
      mutate(avvikelse = faktiskt - typiskt, manad_sen = manad_sen, ar_sen = ar_sen)
  })

  output$rubrik_manad_komponenter <- renderText({
    df <- manad_komponenter()
    paste0('Förändringens komponenter - ', manad_lang[unique(df$manad_sen)], ' ',
           unique(df$ar_sen), ', ', regionnamn())
  })

  output$tabell_manad_komponenter <- renderDT({
    df <- manad_komponenter()
    tabell <- df %>%
      transmute(
        'Komponent'          = namn,
        'Faktiskt'           = signerad_axel(round(faktiskt)),
        !!paste0('Historiskt (median ', manad_historik_ar, ' år)') :=
          signerad_axel(round(typiskt)),
        'Avvikelse'          = signerad_axel(round(avvikelse))
      )
    datatable(tabell, rownames = FALSE, options = list(dom = 't', ordering = FALSE, paging = FALSE))
  })

  # ==== Nedladdning av dataset (sidopanelen) =================================

  # "Alla dataset" i valet betyder att allt tas med, oavsett vad som i övrigt
  # är markerat i samma listruta.
  nedladdning_valda_namn <- reactive({
    req(input$nedladdning_val)
    if ('Alla dataset' %in% input$nedladdning_val) {
      names(nedladdning_dataset)
    } else {
      intersect(input$nedladdning_val, names(nedladdning_dataset))
    }
  })

  # Vilka av de valda dataseten som är för stora för att tas med (styrs av
  # nedladdning_max_rader i global.R).
  nedladdning_for_stora <- reactive({
    namn <- nedladdning_valda_namn()
    namn[vapply(namn, function(n) nrow(nedladdning_dataset[[n]]) > nedladdning_max_rader,
                logical(1))]
  })

  output$nedladdning_info <- renderUI({
    req(input$nedladdning_val)
    stora <- nedladdning_for_stora()
    if (length(stora) == 0) return(NULL)
    div(class = 'rd-info',
        HTML(paste0('<strong>Obs!</strong> ', paste(stora, collapse = ', '),
                    ' innehåller fler än ', fmt(nedladdning_max_rader),
                    ' rader och tas inte med i nedladdningen.')))
  })

  output$nedladdning_download <- downloadHandler(
    filename = function() {
      namn <- nedladdning_valda_namn()
      if (length(namn) == 1) {
        paste0(sanera_filnamn(namn), '_', Sys.Date(), '.xlsx')
      } else {
        paste0('befolkningsdata_dalarna_', Sys.Date(), '.xlsx')
      }
    },
    content = function(file) {
      namn <- nedladdning_valda_namn()
      validate(need(length(namn) > 0, 'Inget dataset valt.'))

      ark <- list()
      for (n in namn) {
        df <- nedladdning_dataset[[n]]
        arknamn <- sanera_arknamn(n)
        if (nrow(df) > nedladdning_max_rader) {
          ark[[arknamn]] <- tibble(
            Meddelande = paste0('Datasetet "', n, '" innehåller ', fmt(nrow(df)),
                                ' rader, vilket överstiger gränsen på ',
                                fmt(nedladdning_max_rader),
                                ' rader för nedladdning, och exkluderades.'))
        } else {
          ark[[arknamn]] <- df
        }
      }
      write_xlsx(ark, path = file)
    }
  )

})
