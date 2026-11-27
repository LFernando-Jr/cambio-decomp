# Decomposição global / EM comum / Brasil -----------------------------------
# Ortogonalização sequencial (a ordem É a hipótese):
#   dólar global (DXY contra desenvolvidas) -> EM comum (pares sem DXY) ->
#   risco-país (EMBI sem global e EM) -> juros (diferencial sem os anteriores)
#   -> resíduo = Brasil idiossincrático.
# Fatores ortogonais: parcelas de variância aditivas. Contabilidade, não
# causalidade.

pares_em = c(MXN = "DEXMXUS", ZAR = "DEXSFUS", KRW = "DEXKOUS", INR = "DEXINUS")

estimar_decomp = function(mens, corte, amostra_ini) {
  ext = mens %>%
    transmute(
      date,
      d_fx = dlog(usdbrl),
      d_nom = (swap - dgs1) - lag(swap - dgs1),
      d_dxy_af = dlog(dxy_af),
      d_em = (dlog(MXN) + dlog(ZAR) + dlog(KRW) + dlog(INR)) / 4,
      d_embi = (embi - lag(embi)) / 100
    ) %>%
    filter(date >= amostra_ini) %>%
    drop_na(d_fx, d_nom, d_dxy_af, d_em)

  est = drop_na(ext) # meses com EMBI publicado
  ext = filter(ext, date >= min(est$date)) # só imputa meses FINAIS

  aux = list(
    em = lm(d_em ~ d_dxy_af, data = est),
    risco = lm(d_embi ~ d_dxy_af + d_em, data = est),
    juros = lm(d_nom ~ d_dxy_af + d_em + d_embi, data = est)
  )

  # Meses sem EMBIG: EMBI imputado pelo previsto -> fator de risco zero; o
  # movimento efetivo do risco cai no Brasil idiossincrático.
  b2 = ext %>%
    mutate(
      embi_imputado = is.na(d_embi),
      d_embi = coalesce(
        d_embi,
        predict(aux$risco, newdata = pick(everything()))
      ),
      f_glob = d_dxy_af - mean(est$d_dxy_af),
      f_em = d_em - predict(aux$em, newdata = pick(everything())),
      f_risco = d_embi - predict(aux$risco, newdata = pick(everything())),
      f_juros = d_nom - predict(aux$juros, newdata = pick(everything()))
    )

  m2 = lm(
    d_fx ~ f_glob + f_em + f_risco + f_juros,
    data = filter(b2, !embi_imputado)
  )
  beta = coef(m2)

  contrib = b2 %>%
    transmute(
      date,
      total = d_fx,
      `Tendência (média)` = beta[["(Intercept)"]],
      `Dólar global (DXY)` = beta[["f_glob"]] * f_glob,
      `EM comum` = beta[["f_em"]] * f_em,
      `Risco-país (EMBI)` = beta[["f_risco"]] * f_risco,
      `Diferencial de juros` = beta[["f_juros"]] * f_juros
    ) %>%
    mutate(`Brasil idiossincrático` = total - rowSums(pick(-date, -total)))

  parcela_var = contrib %>%
    filter(!b2$embi_imputado) %>%
    summarise(across(
      -c(date, total, `Tendência (média)`),
      ~ var(.x) / var(total)
    )) %>%
    pivot_longer(
      everything(),
      names_to = "componente",
      values_to = "parcela_var"
    )

  sem_embi = format(b2$date[b2$embi_imputado], "%b/%y")
  nota = paste0(
    "Último mês parcial, até ",
    format(corte, "%d/%m/%Y"),
    ".",
    if (length(sem_embi) > 0) {
      paste0(
        " Sem EMBIG publicado em ",
        paste(sem_embi, collapse = ", "),
        ": risco-país incorporado ao componente Brasil."
      )
    }
  )

  list(
    b2 = b2,
    est = est,
    aux = aux,
    modelo = m2,
    beta = beta,
    contrib = contrib,
    parcela_var = parcela_var,
    nota = nota,
    corte = corte
  )
}

# Soma das contribuições numa janela de calendário (n meses)
acumulado = function(contrib, n = 12) {
  contrib %>%
    filter(date > max(date) %m-% months(n)) %>%
    summarise(across(-date, sum)) %>%
    pivot_longer(everything(), names_to = "componente", values_to = "pp")
}

## Contrafactuais -----------------------------------------------------------
# "Sem fator X" = câmbio observado descontada a contribuição ACUMULADA de X
# desde a âncora (último dia antes da janela). DXY na versão "parado"
# (Δ = 0, beta x Δ bruto); demais fatores são resíduos de média zero.
# Cada fator removido individualmente.

contrafactual_mensal = function(dec, mens, n = 12) {
  b = dec$beta
  dec$b2 %>%
    left_join(
      dplyr::select(dec$contrib, date, br = `Brasil idiossincrático`),
      by = "date"
    ) %>%
    filter(date > max(date) %m-% months(n)) %>%
    transmute(
      date,
      c_dxy = b[["f_glob"]] * d_dxy_af,
      c_em = b[["f_em"]] * f_em,
      c_risco = b[["f_risco"]] * f_risco,
      c_juros = b[["f_juros"]] * f_juros,
      c_br = br
    ) %>%
    mutate(across(-date, ~ exp(-cumsum(.x) / 100))) %>%
    left_join(dplyr::select(mens, date, usdbrl), by = "date") %>%
    transmute(
      date,
      Observado = usdbrl,
      `Sem DXY` = usdbrl * c_dxy,
      `Sem EM comum` = usdbrl * c_em,
      `Sem risco-país` = usdbrl * c_risco,
      `Sem juros` = usdbrl * c_juros,
      `Sem Brasil idiossincrático` = usdbrl * c_br
    )
}

# Âncora e pregões da janela diária
janela_diaria = function(cf_m, usdbrl_d, fim) {
  ancora = min(cf_m$date) - 1
  ancora_d = max(usdbrl_d$date[usdbrl_d$date <= ancora])
  usdbrl_d$date[usdbrl_d$date >= ancora_d & usdbrl_d$date <= fim]
}

# Versão diária: variações acumuladas desde a âncora x coeficientes mensais.
# Por linearidade, bate com a mensal nos fins de mês; entre eles é
# extrapolação. EMBI: não há diário -> variação mensal distribuída
# linearmente nos pregões do mês.
contrafactual_diario = function(dec, diarias, swap_d, datas) {
  b = dec$beta
  ce = coef(dec$aux$em)
  cr = coef(dec$aux$risco)
  cj = coef(dec$aux$juros)

  serie = c(
    diarias[c("usdbrl", "dxy_af", "dgs1", names(pares_em))],
    list(swap = swap_d)
  ) %>%
    reduce(full_join, by = "date") %>%
    arrange(date) %>%
    fill(-date, .direction = "down") %>% # feriado num mercado: último valor
    filter(date %in% datas)

  mes_anc = floor_date(min(datas), "month")
  embi_m = dec$b2 %>%
    transmute(mes = date, d_embi) %>% # inclui EMBI imputado
    filter(mes > mes_anc) %>%
    arrange(mes) %>%
    mutate(cum_prev = lag(cumsum(d_embi), default = 0))

  serie %>%
    mutate(
      mes = floor_date(date, "month"),
      k = interval(mes_anc, mes) %/% months(1)
    ) %>%
    mutate(frac = row_number() / n(), .by = mes) %>%
    mutate(frac = if_else(k == 0, 0, frac), K = pmax(k - 1, 0) + frac) %>% # meses decorridos (para interceptos)
    left_join(embi_m, by = "mes") %>%
    mutate(
      X_fx = 100 * log(usdbrl / first(usdbrl)),
      X_dxy = 100 * log(dxy_af / first(dxy_af)),
      X_em = (100 *
        log(MXN / first(MXN)) +
        100 * log(ZAR / first(ZAR)) +
        100 * log(KRW / first(KRW)) +
        100 * log(INR / first(INR))) /
        4,
      X_nom = (swap - dgs1) - first(swap - dgs1),
      X_embi = coalesce(cum_prev, 0) + frac * coalesce(d_embi, 0),
      F_em = X_em - (ce[[1]] * K + ce[["d_dxy_af"]] * X_dxy),
      F_risco = X_embi -
        (cr[[1]] * K + cr[["d_dxy_af"]] * X_dxy + cr[["d_em"]] * X_em),
      F_juros = X_nom -
        (cj[[1]] *
          K +
          cj[["d_dxy_af"]] * X_dxy +
          cj[["d_em"]] * X_em +
          cj[["d_embi"]] * X_embi),
      C_br = X_fx -
        (b[["(Intercept)"]] *
          K +
          b[["f_glob"]] * (X_dxy - mean(dec$est$d_dxy_af) * K) +
          b[["f_em"]] * F_em +
          b[["f_risco"]] * F_risco +
          b[["f_juros"]] * F_juros),
      Observado = usdbrl,
      `Sem DXY` = usdbrl * exp(-b[["f_glob"]] * X_dxy / 100),
      `Sem EM comum` = usdbrl * exp(-b[["f_em"]] * F_em / 100),
      `Sem risco-país` = usdbrl * exp(-b[["f_risco"]] * F_risco / 100),
      `Sem juros` = usdbrl * exp(-b[["f_juros"]] * F_juros / 100),
      `Sem Brasil idiossincrático` = usdbrl * exp(-C_br / 100)
    )
}

# Fins de mês do diário x mensal (devem bater) e beta do DXY em outras
# frequências (o diário extrapola o beta mensal).
checar_contrafactual = function(cf_d, cf_m, dec, diarias) {
  cols = c(
    "Sem DXY",
    "Sem EM comum",
    "Sem risco-país",
    "Sem juros",
    "Sem Brasil idiossincrático"
  )
  consistencia = cf_d %>%
    slice_max(date, n = 1, by = mes) %>%
    dplyr::select(date = mes, all_of(cols)) %>%
    pivot_longer(-date, values_to = "diario") %>%
    inner_join(
      pivot_longer(
        dplyr::select(cf_m, date, all_of(cols)),
        -date,
        values_to = "mensal"
      ),
      by = c("date", "name")
    ) %>%
    mutate(dif = diario - mensal)

  d = inner_join(diarias$usdbrl, diarias$dxy_af, by = "date") %>%
    filter(between(date, min(dec$est$date), max(dec$est$date) + months(1))) %>%
    arrange(date) %>%
    mutate(
      d1_brl = 100 * (log(usdbrl) - lag(log(usdbrl))),
      d1_dxy = 100 * (log(dxy_af) - lag(log(dxy_af))),
      d5_brl = 100 * (log(usdbrl) - lag(log(usdbrl), 5)),
      d5_dxy = 100 * (log(dxy_af) - lag(log(dxy_af), 5))
    )
  semanal = d[seq(6, nrow(d), by = 5), ]

  betas = tibble(
    frequencia = c("mensal (modelo)", "semanal", "diária"),
    beta = c(
      dec$beta[["f_glob"]],
      coef(lm(d5_brl ~ d5_dxy, data = semanal))[[2]],
      coef(lm(d1_brl ~ d1_dxy, data = d))[[2]]
    )
  )

  list(
    consistencia = consistencia,
    max_dif = max(abs(consistencia$dif)),
    betas = betas
  )
}
