# Montagem das bases --------------------------------------------------------

## Diferencial de juros (mensal, fim de mês) -------------------------------
# Ex-ante: swap 360 (B3) x Focus 12m; DGS1 x expectativa de 1 ano (Cleveland).
# Ex-post: Selic x IPCA 12m; Fed Funds x CPI/PCE.

montar_df_diferencial = function(
  swap,
  focus,
  selic,
  ipca,
  dgs1,
  expinf_us,
  fedfunds,
  cpi,
  pce,
  real_us_cf,
  inicio,
  maxgap = 2
) {
  grade = tibble(
    date = seq(
      floor_date(inicio, "month"),
      floor_date(Sys.Date(), "month"),
      by = "month"
    )
  )

  perc_movel = function(x, p, n = 60) {
    slider::slide_dbl(
      x,
      ~ quantile(.x, p, na.rm = TRUE),
      .before = n - 1,
      .complete = TRUE
    )
  }

  reduce(
    list(
      swap %>% rename(nom_br_exante = swap) %>% mensalizar("nom_br_exante"),
      mensalizar(focus, "pi_br_exante"),
      selic,
      ipca,
      dgs1,
      expinf_us,
      fedfunds,
      cpi,
      pce,
      real_us_cf
    ),
    left_join,
    by = "date",
    .init = grade
  ) %>%
    arrange(date) %>%
    # carry-forward limitado: cobre defasagem de divulgação sem inventar história
    mutate(across(
      -date,
      ~ zoo::na.locf(.x, na.rm = FALSE, maxgap = maxgap)
    )) %>%
    mutate(
      real_br_exante = deflacionar(nom_br_exante, pi_br_exante),
      real_us_exante = deflacionar(nom_us_exante, pi_us_exante),
      dif_nom_exante = nom_br_exante - nom_us_exante,
      dif_real_exante = real_br_exante - real_us_exante,
      dif_pi_exante = pi_br_exante - pi_us_exante,
      real_br_expost = deflacionar(nom_br_expost, pi_br_expost),
      real_us_expost_cpi = deflacionar(nom_us_expost, pi_us_cpi),
      real_us_expost_pce = deflacionar(nom_us_expost, pi_us_pce),
      dif_nom_expost = nom_br_expost - nom_us_expost,
      dif_real_expost_cpi = real_br_expost - real_us_expost_cpi,
      dif_real_expost_pce = real_br_expost - real_us_expost_pce
    ) %>%
    mutate(across(
      c(dif_real_exante, dif_nom_exante, dif_real_expost_cpi),
      list(
        p25 = ~ perc_movel(.x, .25),
        p50 = ~ perc_movel(.x, .50),
        p75 = ~ perc_movel(.x, .75)
      )
    ))
}

## Base mensal das regressões (pesquisa) -----------------------------------
# Variações mensais: câmbio, diferenciais e controles. Corta o mês corrente
# (parcial) e meses sem EMBI/commodities.

montar_base_mensal = function(
  df_dif,
  cambio_d,
  dxy,
  vix,
  cmd,
  embi,
  amostra_ini
) {
  df_dif %>%
    dplyr::select(date, dif_nom_exante, dif_real_exante, dif_pi_exante) %>%
    left_join(mensalizar(cambio_d, "usdbrl"), by = "date") %>%
    left_join(dxy, by = "date") %>%
    left_join(vix, by = "date") %>%
    left_join(cmd, by = "date") %>%
    left_join(embi, by = "date") %>%
    arrange(date) %>%
    mutate(
      d_fx = dlog(usdbrl), # % a.m.; > 0 = BRL deprecia
      d_nom = dif_nom_exante - lag(dif_nom_exante),
      d_real = dif_real_exante - lag(dif_real_exante),
      d_pi = dif_pi_exante - lag(dif_pi_exante),
      d_dxy = dlog(dxy),
      d_vix = vix - lag(vix),
      d_embi = (embi - lag(embi)) / 100, # p.p.
      d_cmd = dlog(cmd)
    ) %>%
    filter(between(
      date,
      amostra_ini,
      floor_date(Sys.Date(), "month") - months(1)
    )) %>%
    drop_na(d_fx, d_nom, d_real, d_pi, d_dxy, d_vix, d_embi, d_cmd)
}

## Base da decomposição (produto) ------------------------------------------
# Séries diárias cortadas na MESMA data (a última comum) e mensalizadas por
# fim de mês. O mês corrente entra parcial, até o corte.
# diarias: lista nomeada de tibbles (date, <nome>) com nomes usdbrl, swap,
# dgs1, dxy_af e os pares EM.

montar_mens = function(diarias, embi, tolerancia_dias = 15) {
  ultimas = map(diarias, \(d) max(d$date))
  defas = checar_defasagem(diarias, tolerancia_dias, Sys.Date(), acao = "stop")
  corte = min(do.call(c, ultimas))

  mens = imap(diarias, \(d, nome) {
    d %>% filter(date <= corte) %>% mensalizar(nome)
  }) %>%
    reduce(full_join, by = "date") %>%
    arrange(date) %>%
    left_join(embi, by = "date")

  list(mens = mens, corte = corte, defasagem = defas)
}
