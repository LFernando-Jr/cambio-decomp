# Decomposição do câmbio (USDBRL) e diferencial de juros — pipeline targets
# Rodar: targets::tar_make()          (tudo)
#        targets::tar_make(starts_with("prod_"))   (só o produto)
# Ver:   targets::tar_read(dec)$contrib, tar_read(chk_cf), tar_visnetwork()

library(targets)

options(rb3.cachedir = file.path(getwd(), "data", "rb3-cache")) # cache da B3 persistente

tar_option_set(
  # Só o que é chamado sem `pkg::`. zoo, slider, sandwich, lmtest, car,
  # strucchange e MASS são usados com `::` (precisam estar instalados, não anexados).
  # MASS anexado depois do tidyverse mascararia dplyr::select().
  packages = c(
    "tidyverse",
    "lubridate",
    "fredr",
    "rbcb",
    "sidrar",
    "GetBCBData",
    "ipeadatar",
    "rb3",
    "bizdays",
    "jsonlite"
  ),
  format = "rds"
)

stopifnot(
  "Defina FRED_API_KEY no .Renviron" = nzchar(Sys.getenv("FRED_API_KEY"))
)
fredr::fredr_set_key(Sys.getenv("FRED_API_KEY"))

tar_source("R")

params = list(
  inicio = as.Date("2003-01-01"),
  amostra_ini = as.Date("2006-01-01"), # DTWEXBGS/DTWEXAFEGS começam em 2006
  janela = 60, # meses, regressões móveis
  h_min = .15, # regime mínimo nos testes de quebra
  svar_ini = NULL # ex.: as.Date("2015-08-01") (regime pós-quebra)
)

# Coleta sempre re-executa; o que vem depois só roda se o dado mudou.
sempre = tar_cue(mode = "always")

list(
  # ---- Coleta: Brasil -----------------------------------------------------
  tar_target(cambio_d, coletar_sgs(1, "usdbrl", params$inicio), cue = sempre),
  tar_target(swap_m, coletar_swap_360(params$inicio), cue = sempre),
  tar_target(focus_d, coletar_focus_12m(params$inicio), cue = sempre),
  tar_target(selic_m, coletar_selic_mensal(params$inicio), cue = sempre),
  tar_target(ipca_m, coletar_ipca_12m(params$inicio), cue = sempre),
  tar_target(embi_m, coletar_bcrp_mensal("PN01131XM", "embi"), cue = sempre),
  tar_target(swap_ipea, coletar_swap_ipea_media(params$inicio), cue = sempre),

  # ---- Coleta: EUA e global (FRED) ----------------------------------------
  tar_target(
    dgs1_m,
    coletar_fred("DGS1", "nom_us_exante", params$inicio, "m", "eop"),
    cue = sempre
  ),
  tar_target(
    dgs1_avg,
    coletar_fred("DGS1", "nom_us_exante", params$inicio, "m", "avg"),
    cue = sempre
  ),
  tar_target(
    expinf_m,
    coletar_fred("EXPINF1YR", "pi_us_exante", params$inicio, "m"),
    cue = sempre
  ),
  tar_target(
    fedfunds_m,
    coletar_fred("FEDFUNDS", "nom_us_expost", params$inicio, "m"),
    cue = sempre
  ),
  tar_target(
    cpi_m,
    coletar_fred("CPIAUCSL", "pi_us_cpi", params$inicio, "m", units = "pc1"),
    cue = sempre
  ),
  tar_target(
    pce_m,
    coletar_fred("PCEPI", "pi_us_pce", params$inicio, "m", units = "pc1"),
    cue = sempre
  ),
  tar_target(
    realcf_m,
    coletar_fred("REAINTRATREARAT1YE", "real_us_checagem", params$inicio, "m"),
    cue = sempre
  ),
  tar_target(
    dxy_m,
    coletar_fred("DTWEXBGS", "dxy", params$inicio, "m", "eop"),
    cue = sempre
  ),
  tar_target(
    dxy_avg,
    coletar_fred("DTWEXBGS", "dxy", params$inicio, "m", "avg"),
    cue = sempre
  ),
  tar_target(
    vix_m,
    coletar_fred("VIXCLS", "vix", params$inicio, "m", "eop"),
    cue = sempre
  ),
  tar_target(
    vix_avg,
    coletar_fred("VIXCLS", "vix", params$inicio, "m", "avg"),
    cue = sempre
  ),
  tar_target(
    cmd_m,
    coletar_fred("PALLFNFINDEXM", "cmd", params$inicio),
    cue = sempre
  ),
  tar_target(dgs1_d, coletar_fred("DGS1", "dgs1", params$inicio), cue = sempre),
  tar_target(
    dxyaf_d,
    coletar_fred("DTWEXAFEGS", "dxy_af", params$inicio),
    cue = sempre
  ),
  tar_target(
    pares_d,
    imap(pares_em, \(id, n) coletar_fred(id, n, params$inicio)),
    cue = sempre
  ),

  # ---- Checagem de defasagem (mensais: aviso; diárias: erro em montar_mens) -
  tar_target(
    defasagem_mensal,
    checar_defasagem(
      list(
        swap = swap_m,
        focus = focus_d,
        selic = selic_m,
        ipca = ipca_m,
        dgs1 = dgs1_m,
        expinf_us = expinf_m,
        fedfunds = fedfunds_m,
        cpi = cpi_m,
        pce = pce_m,
        embi = embi_m,
        dxy = dxy_m,
        cmd = cmd_m
      ),
      tolerancia_dias = 75,
      referencia = floor_date(Sys.Date(), "month"),
      acao = "warning"
    )
  ),

  # ---- Bases --------------------------------------------------------------
  tar_target(
    df_dif,
    montar_df_diferencial(
      swap_m,
      focus_d,
      selic_m,
      ipca_m,
      dgs1_m,
      expinf_m,
      fedfunds_m,
      cpi_m,
      pce_m,
      realcf_m,
      params$inicio
    )
  ),
  tar_target(
    diarias,
    c(
      list(usdbrl = cambio_d, swap = swap_m, dgs1 = dgs1_d, dxy_af = dxyaf_d),
      pares_d
    )
  ),
  tar_target(mens, montar_mens(diarias, embi_m)),
  tar_target(
    base_m,
    montar_base_mensal(
      df_dif,
      cambio_d,
      dxy_m,
      vix_m,
      cmd_m,
      embi_m,
      params$amostra_ini
    )
  ),

  # ---- Modelo: decomposição e contrafactuais ------------------------------
  tar_target(dec, estimar_decomp(mens$mens, mens$corte, params$amostra_ini)),
  tar_target(acumulado_12m, acumulado(dec$contrib, 12)),
  tar_target(cf_m, contrafactual_mensal(dec, mens$mens)),
  tar_target(datas_cf, janela_diaria(cf_m, cambio_d, max(dxyaf_d$date))),
  tar_target(swap_d, coletar_swap_pre_diario(datas_cf)),
  tar_target(cf_d, contrafactual_diario(dec, diarias, swap_d, datas_cf)),
  tar_target(chk_cf, checar_contrafactual(cf_d, cf_m, dec, diarias)),

  # ---- Produto (gráficos) ---------------------------------------------------
  tar_target(prod_diferencial, graficos_diferencial(df_dif), format = "file"),
  tar_target(prod_decomp, grafico_decomp(dec), format = "file"),
  tar_target(prod_cascata, grafico_cascata(dec), format = "file"),
  tar_target(
    prod_contrafactual,
    graficos_contrafactual(cf_m, cf_d, dec),
    format = "file"
  ),

  # ---- Pesquisa -------------------------------------------------------------
  tar_target(pq_regressoes, regressoes(base_m)),
  tar_target(pq_betas, betas_moveis(base_m, params$janela, com_se = TRUE)),
  tar_target(pq_outliers, robustez_outliers(base_m, params$janela)),
  tar_target(pq_quebras, quebras_estruturais(base_m, params$h_min)),
  tar_target(
    base_media,
    montar_base_media(
      cambio_d,
      swap_ipea,
      focus_d,
      dgs1_avg,
      expinf_m,
      dxy_avg,
      vix_avg,
      cmd_m,
      embi_m,
      params$amostra_ini
    )
  ),
  tar_target(
    pq_agregacao,
    robustez_agregacao(base_m, base_media, params$janela, params$h_min)
  ),
  tar_target(pq_svar, svar_sinal(dec, params$svar_ini)),
  tar_target(
    pq_graficos,
    graficos_pesquisa(pq_betas, pq_outliers, pq_quebras, pq_agregacao, pq_svar),
    format = "file"
  )
)
