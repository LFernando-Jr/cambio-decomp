# Coleta de dados ----------------------------------------------------------
# Toda série sai como tibble(date, <nome>). Nenhuma transformação aqui além
# de padronizar nomes e datas.

## Fontes genéricas --------------------------------------------------------

# GetBCBData >= 0.8 trocou first.date/ref.date por first_date/ref_date.
# Chamada posicional + rename por nome aceitam as duas versões.
sgs_bruto = function(id, inicio) {
  d = GetBCBData::gbcbd_get_series(id, inicio)
  col = intersect(c("ref_date", "ref.date"), names(d))[1]
  stopifnot("GetBCBData: coluna de data não encontrada" = !is.na(col))
  d %>% rename(date = all_of(col))
}

coletar_sgs = function(id, nome, inicio) {
  sgs_bruto(id, inicio) %>%
    transmute(date = as.Date(date), !!nome := value)
}

# frequency = NULL -> série no formato original (diária, se for diária)
coletar_fred = function(
  id,
  nome,
  inicio,
  frequency = NULL,
  agg = "avg",
  units = "lin"
) {
  args = list(series_id = id, observation_start = inicio, units = units)
  if (!is.null(frequency)) {
    args = c(args, list(frequency = frequency, aggregation_method = agg))
  }
  do.call(fredr::fredr, args) %>%
    transmute(date, !!nome := value) %>%
    drop_na()
}

# Séries do BCRP (BC do Peru). EMBIG Brasil: PN01131XM, média mensal, bps.
coletar_bcrp_mensal = function(
  codigo,
  nome,
  ini = "2003-1",
  fim = format(Sys.Date(), "%Y-%m")
) {
  url = sprintf(
    "https://estadisticas.bcrp.gob.pe/estadisticas/series/api/%s/json/%s/%s",
    codigo,
    ini,
    fim
  )
  j = jsonlite::fromJSON(url)
  meses = c(
    Ene = 1,
    Feb = 2,
    Mar = 3,
    Abr = 4,
    May = 5,
    Jun = 6,
    Jul = 7,
    Ago = 8,
    Sep = 9,
    Oct = 10,
    Nov = 11,
    Dic = 12
  )
  tibble(periodo = j$periods$name, valor = unlist(j$periods$values)) %>%
    mutate(
      mes = meses[str_sub(periodo, 1, 3)],
      ano = as.integer(str_extract(periodo, "\\d+$")),
      ano = if_else(ano < 100L, 2000L + ano, ano),
      date = lubridate::make_date(ano, mes, 1),
      !!nome := suppressWarnings(as.numeric(valor))
    ) %>% # "n.d." -> NA
    filter(!is.na(date), !is.na(.data[[nome]])) %>%
    dplyr::select(date, all_of(nome))
}

## Séries específicas ------------------------------------------------------

coletar_focus_12m = function(inicio) {
  rbcb::get_twelve_months_inflation_expectations("IPCA") %>%
    filter(base == 0, smoothed == "S", date >= inicio) %>%
    transmute(date, pi_br_exante = median)
}

coletar_selic_mensal = function(inicio) {
  # SGS 4189: acumulada no mês, anualizada
  sgs_bruto(4189, inicio) %>%
    transmute(
      date = lubridate::floor_date(as.Date(date), "month"),
      nom_br_expost = value
    )
}

coletar_ipca_12m = function(inicio) {
  sidrar::get_sidra(
    x = 1737,
    api = "/t/1737/n1/all/v/2265/p/all/d/v2265%202"
  ) %>%
    as_tibble() %>%
    transmute(
      date = lubridate::floor_date(
        parse_date(`Mês (Código)`, format = "%Y%m"),
        "month"
      ),
      pi_br_expost = Valor
    ) %>%
    filter(date >= inicio)
}

# Swap DI x pré 360 dias: curva PRE da B3 (rb3) no último dia útil de cada
# mês + todos os dias úteis do mês corrente. O Ipeadata (BMF12_SWAPDI36012)
# é média mensal e parou em nov/2025: fica como checagem e fallback.
curva_pre_360 = function(datas) {
  rb3::yc_brl_get() %>%
    filter(refdate %in% datas) %>%
    collect() %>%
    mutate(dc = as.numeric(forward_date - refdate)) %>%
    summarise(
      swap = approx(dc, r_252, xout = 360)$y * 100, # vértice 360 dias corridos
      .by = refdate
    ) %>%
    transmute(date = refdate, swap) %>%
    drop_na() %>%
    arrange(date)
}

coletar_swap_360 = function(inicio, cal = "Brazil/ANBIMA") {
  hoje = Sys.Date()
  meses = seq(
    floor_date(inicio, "month"),
    floor_date(hoje, "month") - months(1),
    by = "month"
  )
  fim_mes = bizdays::preceding(ceiling_date(meses, "month") - 1, cal)
  mes_atual = bizdays::bizseq(
    floor_date(hoje, "month"),
    bizdays::preceding(hoje - 1, cal),
    cal
  )

  rb3::fetch_marketdata(
    "b3-reference-rates",
    refdate = c(fim_mes, mes_atual),
    curve_name = "PRE"
  )

  # Fim de mês sem arquivo (ex.: 31/12): recua até 3 dias úteis
  for (i in 1:3) {
    ok = rb3::yc_brl_get() %>% distinct(refdate) %>% collect() %>% pull(refdate)
    falta = meses[!meses %in% floor_date(ok, "month")]
    if (length(falta) == 0) {
      break
    }
    rb3::fetch_marketdata(
      "b3-reference-rates",
      refdate = bizdays::offset(
        bizdays::preceding(ceiling_date(falta, "month") - 1, cal),
        -i,
        cal
      ),
      curve_name = "PRE"
    )
  }

  b3 = rb3::yc_brl_get() %>% distinct(refdate) %>% collect() %>% pull(refdate)
  b3 = curva_pre_360(b3[b3 >= inicio])

  ipea = coletar_swap_ipea_media(inicio)
  comp = b3 %>%
    mutate(date = floor_date(date, "month")) %>%
    slice_max(date, n = 1, by = date) %>%
    inner_join(ipea, by = "date", suffix = c("_b3", "_ipea"))
  message(
    "Swap B3 (fim de mês) x Ipeadata (média): ",
    nrow(comp),
    " meses | dif. média ",
    round(mean(comp$swap_b3 - comp$swap_ipea), 3),
    " p.p. | desvio ",
    round(sd(comp$swap_b3 - comp$swap_ipea), 3),
    " p.p."
  )

  fallback = ipea %>%
    filter(!date %in% floor_date(b3$date, "month")) %>%
    mutate(date = ceiling_date(date, "month") - 1)
  if (nrow(fallback) > 0) {
    warning(
      nrow(fallback),
      " meses sem curva B3, preenchidos com Ipeadata (média): ",
      paste(format(fallback$date, "%m/%Y"), collapse = ", ")
    )
  }

  bind_rows(b3, fallback) %>% arrange(date)
}

# Swap diário em datas específicas (janela do contrafactual)
coletar_swap_pre_diario = function(datas) {
  rb3::fetch_marketdata(
    "b3-reference-rates",
    refdate = datas,
    curve_name = "PRE"
  )
  curva_pre_360(datas)
}

coletar_swap_ipea_media = function(inicio) {
  ipeadatar::ipeadata("BMF12_SWAPDI36012") %>%
    transmute(date = floor_date(date, "month"), swap = value) %>%
    filter(date >= floor_date(inicio, "month")) %>%
    drop_na()
}

## Checagem de defasagem ----------------------------------------------------
# Série parada + carry-forward = dado congelado sem aviso (foi o que
# aconteceu com o swap do Ipeadata). `referencia`: hoje para diárias, 1º dia
# do mês corrente para mensais.

checar_defasagem = function(
  series,
  tolerancia_dias,
  referencia,
  acao = c("stop", "warning")
) {
  acao = match.arg(acao)
  tab = imap(series, \(d, nome) {
    ult = max(d$date[!is.na(d[[2]])])
    tibble(serie = nome, ultima_obs = ult, dias = as.numeric(referencia - ult))
  }) %>%
    list_rbind()
  paradas = filter(tab, dias > tolerancia_dias)
  if (nrow(paradas) > 0) {
    msg = paste0(
      "Séries defasadas (> ",
      tolerancia_dias,
      " dias): ",
      paste(paradas$serie, collapse = ", ")
    )
    if (acao == "stop") stop(msg) else warning(msg)
  }
  tab
}
