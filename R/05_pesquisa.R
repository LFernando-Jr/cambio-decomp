# Pesquisa: juros, risco e câmbio ------------------------------------------
# Pergunta: o USDBRL responde ao diferencial de juros além de dólar global e
# risco-país? Real e inflação esperada entram diferente? A relação mudou?
# Achado provisório (swap B3 fim de mês): desde ~2015, curva abrindo vem
# com BRL depreciando (canal de risco). Pendente: robustez à agregação.

controles = "d_dxy + d_vix + d_embi + d_cmd"

specs_teste = list(
  "1. Nominal" = d_fx ~ d_nom,
  "2. Real + Inflação" = d_fx ~ d_real + d_pi,
  "3. Nominal + controles" = as.formula(paste("d_fx ~ d_nom +", controles)),
  "4. Decomp. + controles" = as.formula(paste(
    "d_fx ~ d_real + d_pi +",
    controles
  )),
  "5. Decomp. defasada" = as.formula(paste(
    "d_fx ~ lag_real + lag_pi +",
    controles
  ))
)

coeficientes = function(m, vcov_fun = nw) {
  ct = lmtest::coeftest(m, vcov. = vcov_fun(m))
  tibble(
    termo = rownames(ct),
    coef = ct[, 1],
    se = ct[, 2],
    t = ct[, 3],
    p = ct[, 4]
  )
}

## 1. Regressões e Wald -----------------------------------------------------

regressoes = function(base) {
  d = base %>%
    mutate(lag_real = lag(d_real), lag_pi = lag(d_pi)) %>%
    drop_na(lag_real, lag_pi)
  modelos = map(specs_teste, \(f) lm(f, data = d))

  tabela = imap(modelos, \(m, nome) {
    mutate(coeficientes(m), modelo = nome, .before = 1)
  }) %>%
    list_rbind() %>%
    filter(termo != "(Intercept)")

  ajuste = imap(modelos, \(m, nome) {
    tibble(modelo = nome, n = nobs(m), r2_adj = summary(m)$adj.r.squared)
  }) %>%
    list_rbind()

  # H0: beta_real = beta_pi (se não rejeita, o nominal basta)
  wald = list(
    "2. sem controles" = car::linearHypothesis(
      modelos[[2]],
      "d_real = d_pi",
      vcov. = nw(modelos[[2]])
    ),
    "4. com controles" = car::linearHypothesis(
      modelos[[4]],
      "d_real = d_pi",
      vcov. = nw(modelos[[4]])
    ),
    "5. defasada" = car::linearHypothesis(
      modelos[[5]],
      "lag_real = lag_pi",
      vcov. = nw(modelos[[5]])
    )
  ) %>%
    imap(\(h, nome) tibble(spec = nome, F = h$F[2], p = h$`Pr(>F)`[2])) %>%
    list_rbind()

  list(tabela = tabela, ajuste = ajuste, wald = wald)
}

## 2. Betas móveis e robustez a outliers ------------------------------------

betas_moveis = function(
  base,
  janela = 60,
  metodo = c("ols", "rob"),
  com_se = FALSE
) {
  metodo = match.arg(metodo)
  f = specs_teste[["4. Decomp. + controles"]]
  map(janela:nrow(base), \(i) {
    d = base[(i - janela + 1):i, ]
    m = if (metodo == "ols") {
      lm(f, data = d)
    } else {
      tryCatch(MASS::rlm(f, data = d, maxit = 100), error = \(e) NULL)
    }
    if (is.null(m)) {
      return(NULL)
    }
    out = tibble(
      date = base$date[i],
      termo = c("d_real", "d_pi"),
      coef = unname(coef(m)[c("d_real", "d_pi")])
    )
    if (com_se) {
      # lag fixo: banda automática estoura em janelas curtas
      out$se = sqrt(diag(nw(m, lag = 3))[c("d_real", "d_pi")])
    }
    out
  }) %>%
    list_rbind() %>%
    mutate(
      termo = dplyr::recode(
        termo,
        d_real = "Diferencial real",
        d_pi = "Diferencial de inflação esperada"
      )
    )
}

robustez_outliers = function(base, janela = 60) {
  m4 = lm(specs_teste[["4. Decomp. + controles"]], data = base)
  extremos = base$date[abs(rstandard(m4)) > 3]
  list(
    extremos = extremos,
    betas = bind_rows(
      "MQO" = betas_moveis(base, janela, "ols"),
      "MQO sem extremos" = betas_moveis(
        filter(base, !date %in% extremos),
        janela,
        "ols"
      ),
      "Robusta (Huber)" = betas_moveis(base, janela, "rob"),
      .id = "metodo"
    )
  )
}

## 3. Quebras estruturais ---------------------------------------------------

sup_wald_diferencial = function(base, h_min = .15) {
  d = as.data.frame(base)
  n = nrow(d)
  cand = ceiling(h_min * n):floor((1 - h_min) * n)
  w = map_dbl(cand, \(t) {
    dd = d %>% mutate(d_nom_pos = d_nom * (row_number() > t))
    m = lm(d_fx ~ d_nom + d_nom_pos + d_dxy + d_vix + d_embi + d_cmd, data = dd)
    unname(coef(m)["d_nom_pos"]^2 / nw(m, lag = 3)["d_nom_pos", "d_nom_pos"])
  })
  lambda = (1 - h_min)^2 / h_min^2
  list(
    sequencia = tibble(date = d$date[cand], wald = w),
    resumo = tibble(
      sup_wald = max(w),
      data_quebra = d$date[cand[which.max(w)]],
      p_valor = tryCatch(
        strucchange:::pvalue.Fstats(
          max(w),
          type = "supF",
          k = 1,
          lambda = lambda
        ),
        error = \(e) NA_real_
      )
    )
  )
}

quebras_estruturais = function(base, h_min = .15, n_forcado = 2) {
  nw3 = function(x, ...) nw(x, lag = 3)
  f = specs_teste[["3. Nominal + controles"]]
  d = as.data.frame(base)

  supf = strucchange::sctest(
    strucchange::Fstats(f, data = d, from = h_min, vcov. = nw3),
    type = "supF"
  )
  bp = strucchange::breakpoints(f, data = d, h = h_min)
  bic = summary(bp)$RSS["BIC", ]
  idx = strucchange::breakpoints(bp)$breakpoints
  n_q = if (all(is.na(idx))) 0L else length(idx)
  n_usado = if (n_q == 0L) n_forcado else n_q # 0 por BIC: regimes só descritivos

  ic = confint(bp, breaks = n_usado, vcov. = nw3)$confint
  lim = \(i) d$date[pmin(pmax(i, 1), nrow(d))]
  datas = tibble(inf = lim(ic[, 1]), data = lim(ic[, 2]), sup = lim(ic[, 3]))

  d$regime = strucchange::breakfactor(bp, breaks = n_usado, label = "R")
  rotulos = d %>%
    summarise(ini = min(date), fim = max(date), n = n(), .by = regime) %>%
    mutate(regime = as.character(regime))

  por_regime = function(f, termos) {
    split(d, d$regime) %>%
      imap(\(dd, r) {
        mutate(coeficientes(lm(f, data = dd), nw3), regime = r, .before = 1)
      }) %>%
      list_rbind() %>%
      filter(termo %in% termos) %>%
      left_join(rotulos, by = "regime")
  }

  # Quebra só no beta do diferencial (controles comuns); p otimista: datas
  # estimadas nos mesmos dados
  m_parc = lm(
    d_fx ~ regime + regime:d_nom + d_dxy + d_vix + d_embi + d_cmd,
    data = d
  )
  k = names(coef(m_parc))
  id = grep("d_nom", k)
  L = matrix(0, length(id) - 1, length(k))
  for (j in seq_len(nrow(L))) {
    L[j, id[1]] = -1
    L[j, id[j + 1]] = 1
  }
  parcial = car::linearHypothesis(m_parc, L, vcov. = nw3(m_parc))

  list(
    supF = supf,
    bic = bic,
    n_bic = n_q,
    n_usado = n_usado,
    datas = datas,
    betas_nom = por_regime(f, c("d_nom", "d_dxy", "d_embi")),
    betas_dec = por_regime(
      specs_teste[["4. Decomp. + controles"]],
      c("d_real", "d_pi")
    ),
    teste_parcial = tibble(F = parcial$F[2], p = parcial$`Pr(>F)`[2]),
    sup_wald = sup_wald_diferencial(base, h_min)
  )
}

## 4. Robustez à agregação (tudo em média mensal) ---------------------------
# Na base principal tudo é fim de mês, menos o EMBIG (média). Se o swap em
# fim de mês carrega risco que o EMBI médio não pega, o beta do diferencial
# pode ser risco-país vazando. Aqui tudo em média; amostra até out/2025
# (swap médio do Ipeadata). Compara com a versão fim de mês na MESMA amostra.

montar_base_media = function(
  cambio_d,
  swap_ipea,
  focus,
  dgs1_avg,
  expinf_us,
  dxy_avg,
  vix_avg,
  cmd,
  embi,
  amostra_ini
) {
  reduce(
    list(
      swap_ipea,
      media_mensal(focus, "pi_br_exante"),
      dgs1_avg,
      expinf_us,
      dxy_avg,
      vix_avg,
      cmd,
      embi
    ),
    left_join,
    by = "date",
    .init = media_mensal(cambio_d, "usdbrl")
  ) %>%
    arrange(date) %>%
    mutate(
      dif_nom = swap - nom_us_exante,
      dif_real = deflacionar(swap, pi_br_exante) -
        deflacionar(nom_us_exante, pi_us_exante),
      dif_pi = pi_br_exante - pi_us_exante,
      d_fx = dlog(usdbrl),
      d_nom = dif_nom - lag(dif_nom),
      d_real = dif_real - lag(dif_real),
      d_pi = dif_pi - lag(dif_pi),
      d_dxy = dlog(dxy),
      d_vix = vix - lag(vix),
      d_embi = (embi - lag(embi)) / 100,
      d_cmd = dlog(cmd)
    ) %>%
    filter(date >= amostra_ini) %>%
    drop_na(d_fx, d_nom, d_real, d_pi, d_dxy, d_vix, d_embi, d_cmd)
}

robustez_agregacao = function(base_fim, base_media, janela = 60, h_min = .15) {
  datas = base_fim$date[base_fim$date %in% base_media$date]
  versoes = list(
    "Fim de mês" = filter(base_fim, date %in% datas) %>% arrange(date),
    "Média mensal" = filter(base_media, date %in% datas) %>% arrange(date)
  )

  coefs = imap(versoes, \(d, ver) {
    imap(
      specs_teste[c("3. Nominal + controles", "4. Decomp. + controles")],
      \(f, nome) {
        m = lm(f, data = d)
        mutate(
          coeficientes(m),
          agregacao = ver,
          spec = nome,
          r2_adj = summary(m)$adj.r.squared,
          .before = 1
        )
      }
    ) %>%
      list_rbind()
  }) %>%
    list_rbind() %>%
    filter(termo %in% c("d_nom", "d_real", "d_pi", "d_dxy", "d_embi"))

  list(
    amostra = range(datas),
    coefs = coefs,
    sup_wald = imap(versoes, \(d, ver) {
      mutate(
        sup_wald_diferencial(d, h_min)$resumo,
        agregacao = ver,
        .before = 1
      )
    }) %>%
      list_rbind(),
    betas = imap(versoes, \(d, ver) {
      mutate(betas_moveis(d, janela), agregacao = ver)
    }) %>%
      list_rbind()
  )
}

## 5. SVAR com restrição de sinal -------------------------------------------
# Bloco externo por Cholesky (dólar global -> EM comum); bloco doméstico por
# sinais no impacto: risco (EMBI+, curva+, BRL deprecia), "monetário"
# (curva+, BRL aprecia), outros. IDENTIFICAÇÃO FRACA (~95% de aceitação): só
# o componente global é confiável. O "monetário" não é política monetária
# identificada — para isso, proxy-SVAR com surpresa do Copom.

svar_sinal = function(
  dec,
  svar_ini = NULL,
  p_max = 6,
  n_keep = 500,
  max_try = 50000,
  h_irf = 0:12,
  seed = 42
) {
  set.seed(seed)
  vars = c("d_dxy_af", "d_em", "d_embi", "d_nom", "d_fx")
  iembi = 3
  inom = 4
  ifx = 5
  base = filter(dec$b2, !embi_imputado)
  if (!is.null(svar_ini)) {
    base = filter(base, date >= svar_ini)
  }
  Y = as.matrix(base[, vars])
  k = ncol(Y)

  var_ols = function(Y, p) {
    n = nrow(Y)
    X = cbind(
      1,
      do.call(cbind, map(1:p, \(l) Y[(p - l + 1):(n - l), , drop = FALSE]))
    )
    Yt = Y[(p + 1):n, , drop = FALSE]
    B = solve(crossprod(X), crossprod(X, Yt))
    U = Yt - X %*% B
    list(B = B, U = U, Yt = Yt, Sigma = crossprod(U) / (nrow(Yt) - ncol(X)))
  }
  bic = map_dbl(1:p_max, \(p) {
    v = var_ols(Y[(p_max - p + 1):nrow(Y), ], p)
    Tn = nrow(v$U)
    log(det(crossprod(v$U) / Tn)) + log(Tn) * k * (k * p + 1) / Tn
  })
  p = which.min(bic)
  v = var_ols(Y, p)
  Tn = nrow(v$U)

  A_l = map(1:p, \(l) t(v$B[1 + (l - 1) * k + 1:k, , drop = FALSE]))
  Psi = vector("list", Tn)
  Psi[[1]] = diag(k)
  for (h in seq_len(Tn - 1)) {
    Psi[[h + 1]] = Reduce(
      `+`,
      map(1:min(h, p), \(l) A_l[[l]] %*% Psi[[h - l + 1]])
    )
  }
  PF = t(sapply(Psi, \(P) P[ifx, ]))
  P_chol = t(chol(v$Sigma))

  perms = list(
    c(3, 4, 5),
    c(3, 5, 4),
    c(4, 3, 5),
    c(4, 5, 3),
    c(5, 3, 4),
    c(5, 4, 3)
  )
  identificar = function(A0) {
    for (pm in perms) {
      r = A0[, pm[1]]
      r = r * sign(r[ifx])
      m = A0[, pm[2]]
      m = m * sign(m[inom])
      o = A0[, pm[3]]
      o = o * sign(o[ifx])
      if (r[iembi] > 0 && r[inom] > 0 && m[ifx] < 0) {
        return(cbind(A0[, 1:2], r, m, o))
      }
    }
    NULL
  }

  hist = list()
  irf = list()
  tent = 0
  while (length(hist) < n_keep && tent < max_try) {
    tent = tent + 1
    qrz = qr(matrix(rnorm(9), 3))
    Q = qr.Q(qrz) %*% diag(sign(diag(qr.R(qrz))))
    R5 = diag(k)
    R5[3:5, 3:5] = Q
    A0 = identificar(P_chol %*% R5)
    if (is.null(A0)) {
      next
    }
    E = v$U %*% t(solve(A0))
    TH = PF %*% A0
    contrib = sapply(1:k, \(j) sapply(1:Tn, \(t) sum(TH[1:t, j] * E[t:1, j])))
    hist[[length(hist) + 1]] = cbind(contrib, v$Yt[, ifx] - rowSums(contrib))
    resp = t(sapply(h_irf, \(h) (Psi[[h + 1]] %*% A0[, 4])[c(inom, ifx)])) # 1 d.p.
    irf[[length(irf) + 1]] = apply(resp, 2, cumsum)
  }

  choques = c(
    "Dólar global (DXY)",
    "EM comum",
    "Risco doméstico",
    "Monetário",
    "Outros domésticos",
    "Tendência (média)"
  )
  med = apply(simplify2array(hist), c(1, 2), median)
  colnames(med) = choques
  hist_med = as_tibble(med) %>%
    mutate(
      date = base$date[(p + 1):nrow(base)],
      total = v$Yt[, ifx],
      .before = 1
    )

  I = simplify2array(irf)
  irf_tab = map(1:2, \(i) {
    tibble(
      h = h_irf,
      var = c("Diferencial nominal (p.p.)", "USDBRL acumulado (%)")[i],
      med = apply(I[, i, ], 1, median),
      q16 = apply(I[, i, ], 1, quantile, .16),
      q84 = apply(I[, i, ], 1, quantile, .84)
    )
  }) %>%
    list_rbind()

  list(
    defasagens = p,
    aceitacao = length(hist) / tent,
    hist = hist_med,
    irf = irf_tab,
    fry_pagan_12m = sum(tail(rowSums(med), 12)) - sum(tail(v$Yt[, ifx], 12))
  )
}

## Gráficos da pesquisa -----------------------------------------------------

graficos_pesquisa = function(betas_se, rob, qb, agreg, svar) {
  cores_termo = c(
    "Diferencial real" = pal[["coral"]],
    "Diferencial de inflação esperada" = pal[["cinza"]]
  )

  g1 = ggplot(betas_se, aes(date, coef, colour = termo, fill = termo)) +
    geom_hline(yintercept = 0, linewidth = .3) +
    geom_ribbon(
      aes(ymin = coef - 1.96 * se, ymax = coef + 1.96 * se),
      alpha = .15,
      colour = NA
    ) +
    geom_line(linewidth = .75) +
    scale_colour_manual(
      values = cores_termo,
      aesthetics = c("colour", "fill")
    ) +
    tema_user() +
    labs(
      subtitle = paste(
        "Sensibilidade do USDBRL (% a.m.) a 1 p.p. no diferencial —",
        "regressão móvel de 5 anos, com controles (IC 95%, Newey-West)"
      )
    )

  g2 = ggplot(rob$betas, aes(date, coef, colour = metodo)) +
    geom_hline(yintercept = 0, linewidth = .3) +
    geom_line(linewidth = .75) +
    facet_wrap(~termo, ncol = 1) +
    scale_colour_manual(
      values = c(
        "MQO" = pal[["cafe"]],
        "MQO sem extremos" = pal[["coral"]],
        "Robusta (Huber)" = pal[["cinza"]]
      )
    ) +
    tema_user() +
    labs(
      subtitle = "Betas móveis (5 anos) do USDBRL ao diferencial — robustez a meses extremos"
    )

  reg = qb$betas_nom %>% filter(termo == "d_nom")
  g3 = ggplot() +
    geom_rect(
      data = qb$datas,
      aes(xmin = inf, xmax = sup, ymin = -Inf, ymax = Inf),
      fill = pal[["cinza_claro"]],
      alpha = .6
    ) +
    geom_vline(
      data = qb$datas,
      aes(xintercept = data),
      linetype = "dashed",
      linewidth = .3
    ) +
    geom_hline(yintercept = 0, linewidth = .3) +
    geom_rect(
      data = reg,
      aes(
        xmin = ini,
        xmax = fim,
        ymin = coef - 1.96 * se,
        ymax = coef + 1.96 * se
      ),
      fill = pal[["salmao"]],
      alpha = .3
    ) +
    geom_segment(
      data = reg,
      aes(x = ini, xend = fim, y = coef, yend = coef),
      colour = pal[["cafe"]],
      linewidth = .9
    ) +
    tema_user() +
    labs(
      subtitle = paste(
        "Sensibilidade do USDBRL a 1 p.p. no diferencial nominal, por regime",
        "(Bai-Perron) — IC 95% NW; cinza = IC da data de quebra"
      )
    )

  g4 = ggplot(qb$sup_wald$sequencia, aes(date, wald)) +
    geom_hline(
      yintercept = c(7.1, 8.7),
      linetype = c("dotted", "dashed"),
      linewidth = .3
    ) +
    geom_line(linewidth = .75, colour = pal[["cafe"]]) +
    tema_user() +
    labs(
      subtitle = paste(
        "Wald (HAC) para quebra no beta do diferencial nominal, por data —",
        "valores críticos de Andrews a 10% e 5%"
      )
    )

  g5 = ggplot(agreg$betas, aes(date, coef, colour = agregacao)) +
    geom_hline(yintercept = 0, linewidth = .3) +
    geom_line(linewidth = .75) +
    facet_wrap(~termo, ncol = 1) +
    scale_colour_manual(
      values = c("Fim de mês" = pal[["cafe"]], "Média mensal" = pal[["coral"]])
    ) +
    tema_user() +
    labs(
      subtitle = "Betas móveis (5 anos) — fim de mês x tudo em média mensal (mesma amostra)"
    )

  d6 = svar$hist %>% filter(date > max(date) %m-% months(36))
  long6 = d6 %>%
    dplyr::select(-total) %>%
    pivot_longer(-date) %>%
    mutate(
      name = factor(name, levels = intersect(names(cores_decomp), unique(name)))
    )
  g6 = ggplot() +
    geom_hline(yintercept = 0, linewidth = .3) +
    geom_col(data = long6, aes(date, value, fill = name), width = 25) +
    geom_point(
      data = d6,
      aes(date, total),
      size = 1.3,
      colour = pal[["preto"]]
    ) +
    scale_fill_manual(values = cores_decomp) +
    tema_user(mensal = TRUE) +
    labs(
      subtitle = paste(
        "Decomposição histórica — SVAR com restrição de sinal (mediana).",
        "Só o componente global é confiável."
      )
    )

  g7 = ggplot(svar$irf, aes(h, med)) +
    geom_hline(yintercept = 0, linewidth = .3) +
    geom_ribbon(
      aes(ymin = q16, ymax = q84),
      fill = pal[["salmao"]],
      alpha = .3
    ) +
    geom_line(colour = pal[["cafe"]], linewidth = .75) +
    facet_wrap(~var, scales = "free_y") +
    scale_x_continuous(breaks = seq(0, 12, 3)) +
    tema_base() +
    labs(
      subtitle = "Resposta a choque 'monetário' de 1 d.p. (identificação fraca) — mediana e faixa 16–84%"
    )

  c(
    salvar(g1, "pesquisa_betas_moveis.png"),
    salvar(g2, "pesquisa_betas_robustez.png"),
    salvar(g3, "pesquisa_regimes_baiperron.png"),
    salvar(g4, "pesquisa_wald_quebra.png"),
    salvar(g5, "pesquisa_robustez_agregacao.png"),
    salvar(g6, "pesquisa_svar_decomp.png"),
    salvar(g7, "pesquisa_svar_irf.png")
  )
}
