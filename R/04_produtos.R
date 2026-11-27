# Gráficos do produto (cada função salva e devolve o(s) caminho(s)) --------

## Diferencial de juros ----------------------------------------------------

graficos_diferencial = function(df) {
  linhas = function(d, cores, subtitulo) {
    d |>
      pivot_longer(-date) |>
      drop_na() |>
      ggplot(aes(date, value, colour = name)) +
      geom_hline(yintercept = 0, linewidth = .3) +
      geom_line(linewidth = .75) +
      scale_colour_manual(values = cores) +
      tema_user() +
      labs(subtitle = subtitulo)
  }

  bandas = function(col, subtitulo) {
    df |>
      dplyr::select(
        date,
        valor = all_of(col),
        p25 = all_of(paste0(col, "_p25")),
        p50 = all_of(paste0(col, "_p50")),
        p75 = all_of(paste0(col, "_p75"))
      ) |>
      drop_na(valor) |>
      ggplot(aes(date)) +
      geom_ribbon(
        aes(ymin = p25, ymax = p75),
        fill = pal[["salmao"]],
        alpha = .25
      ) +
      geom_line(
        aes(y = p50, colour = "Mediana móvel (5a)"),
        linewidth = .5,
        linetype = "dashed",
        na.rm = TRUE
      ) +
      geom_line(aes(y = valor, colour = "Diferencial"), linewidth = .75) +
      scale_colour_manual(
        values = c(
          "Diferencial" = pal[["cafe"]],
          "Mediana móvel (5a)" = pal[["coral"]]
        )
      ) +
      tema_user() +
      labs(subtitle = subtitulo)
  }

  c(
    salvar(
      linhas(
        dplyr::select(
          df,
          date,
          Nominal = dif_nom_exante,
          Real = dif_real_exante,
          `Expectativa de inflação` = dif_pi_exante
        ),
        c(
          "Nominal" = pal[["cafe"]],
          "Real" = pal[["coral"]],
          "Expectativa de inflação" = pal[["cinza"]]
        ),
        "Diferencial de juros Brasil x EUA — ex-ante (1 ano), em p.p."
      ),
      "diferencial_decomposicao.png"
    ),
    salvar(
      bandas(
        "dif_real_exante",
        "Diferencial de juros real — ex-ante (1 ano), em p.p."
      ),
      "diferencial_real_exante.png"
    ),
    salvar(
      bandas(
        "dif_nom_exante",
        "Diferencial de juros nominal (carry sem hedge) — 1 ano, em p.p."
      ),
      "diferencial_nominal_exante.png"
    ),
    salvar(
      bandas(
        "dif_real_expost_cpi",
        "Diferencial de juros real — ex-post (Selic/IPCA vs FFR/CPI), em p.p."
      ),
      "diferencial_real_expost.png"
    ),
    salvar(
      linhas(
        dplyr::select(
          df,
          date,
          `Real BR` = real_br_exante,
          `Real EUA` = real_us_exante
        ),
        c("Real BR" = pal[["coral"]], "Real EUA" = pal[["grafite"]]),
        "Juro real ex-ante (1 ano), em % a.a."
      ),
      "juro_real_exante_niveis.png"
    )
  )
}

## Decomposição do câmbio ---------------------------------------------------

grafico_decomp = function(dec, meses = 36) {
  d = dec$contrib |> filter(date > max(date) %m-% months(meses))
  long = d |>
    dplyr::select(-total) |>
    pivot_longer(-date, names_to = "fator", values_to = "valor") |>
    mutate(
      fator = factor(
        fator,
        levels = intersect(names(cores_decomp), unique(fator))
      )
    )

  g = ggplot() +
    geom_hline(yintercept = 0, linewidth = .3) +
    geom_col(data = long, aes(date, valor, fill = fator), width = 25) +
    geom_point(
      data = d,
      aes(date, total),
      size = 1.3,
      colour = pal[["preto"]]
    ) +
    scale_fill_manual(values = cores_decomp) +
    tema_user(
      paste(c(dec$nota, fonte_padrao), collapse = "\n"),
      mensal = TRUE
    ) +
    labs(
      subtitle = paste(
        "Decomposição do USDBRL: global, EM comum e Brasil —",
        "pontos = variação observada, % a.m."
      )
    )
  salvar(g, "cambio_decomp_global_em_brasil.png")
}

grafico_cascata = function(dec, n = 12) {
  ult = filter(dec$contrib, date > max(date) %m-% months(n))
  periodo = paste(
    format(min(ult$date), "%m/%Y"),
    "a",
    format(max(ult$date), "%m/%Y")
  )
  ac = acumulado(dec$contrib, n)
  total = ac$pp[ac$componente == "total"]

  barras = ac |>
    filter(componente != "total") |>
    arrange(componente != "Tendência (média)") |> # tendência primeiro
    mutate(fim = cumsum(pp), ini = lag(fim, default = 0), pos = row_number())
  barras = bind_rows(
    barras,
    tibble(
      componente = "Total",
      pp = total,
      ini = 0,
      fim = total,
      pos = nrow(barras) + 1
    )
  )

  g = ggplot(barras) +
    geom_hline(yintercept = 0, linewidth = .3) +
    geom_rect(
      aes(
        xmin = pos - .4,
        xmax = pos + .4,
        ymin = ini,
        ymax = fim,
        fill = componente
      ),
      show.legend = FALSE
    ) +
    geom_text(
      aes(pos, pmax(ini, fim), label = sprintf("%+.1f", pp)),
      vjust = -.5,
      size = 3.2
    ) +
    scale_fill_manual(values = c(cores_decomp, Total = pal[["preto"]])) +
    scale_x_continuous(
      breaks = barras$pos,
      labels = str_wrap(barras$componente, 12)
    ) +
    scale_y_continuous(expand = expansion(mult = c(.05, .12))) + # espaço para os rótulos
    tema_base(paste(c(dec$nota, fonte_padrao), collapse = "\n")) +
    theme(panel.grid.major.x = element_blank()) +
    labs(
      subtitle = paste0(
        "O que explicou o USDBRL em ",
        n,
        " meses — ",
        periodo,
        ", p.p. (Δlog x 100)"
      )
    )
  salvar(g, "cambio_cascata_12m.png")
}

## Contrafactuais -----------------------------------------------------------

cores_cf = c(
  "Observado" = pal[["preto"]],
  "Sem DXY" = cores_decomp[["Dólar global (DXY)"]],
  "Sem EM comum" = cores_decomp[["EM comum"]],
  "Sem risco-país" = cores_decomp[["Risco-país (EMBI)"]],
  "Sem juros" = cores_decomp[["Diferencial de juros"]],
  "Sem Brasil idiossincrático" = cores_decomp[["Brasil idiossincrático"]]
)

tipos_cf = setNames(rep("solid", length(cores_cf)), names(cores_cf))
tipos_cf[["Sem risco-país"]] = "dashed" # EMBI sem dado diário

grafico_contrafactual = function(
  cf,
  series,
  arquivo,
  subtitulo,
  caption,
  pontos = FALSE
) {
  d = cf |>
    dplyr::select(date, all_of(c("Observado", series))) |>
    pivot_longer(-date) |>
    mutate(name = factor(name, levels = c("Observado", series)))

  g = ggplot(d, aes(date, value, colour = name, linetype = name)) +
    geom_line(linewidth = if (pontos) .75 else .6) +
    scale_colour_manual(values = cores_cf) +
    scale_linetype_manual(values = tipos_cf) +
    tema_user(caption, mensal = TRUE) +
    labs(subtitle = subtitulo)
  if (pontos) {
    g = g + geom_point(size = 1.2)
  }
  salvar(g, arquivo)
}

graficos_contrafactual = function(cf_m, cf_d, dec) {
  fim = max(cf_d$date)
  nota_d = paste0(
    "Dados diários até ",
    format(fim, "%d/%m/%Y"),
    " (defasagem do H.10/FRED). Risco-país (tracejado): EMBIG mensal ",
    "distribuído nos pregões; meses sem EMBIG imputados."
  )
  todas = c(
    "Sem DXY",
    "Sem EM comum",
    "Sem risco-país",
    "Sem juros",
    "Sem Brasil idiossincrático"
  )
  c(
    grafico_contrafactual(
      cf_m,
      "Sem DXY",
      "cambio_contrafactual_sem_dxy.png",
      "USDBRL observado x sem o dólar global (fim de mês, R$/US$)",
      paste(c(dec$nota, fonte_padrao), collapse = "\n"),
      pontos = TRUE
    ),
    grafico_contrafactual(
      cf_d,
      "Sem DXY",
      "cambio_contrafactual_sem_dxy_diario.png",
      paste0(
        "USDBRL diário observado x sem o dólar global — beta mensal (",
        round(dec$beta[["f_glob"]], 2),
        ") aplicado ao DXY acumulado, R$/US$"
      ),
      paste(c(nota_d, fonte_padrao), collapse = "\n")
    ),
    grafico_contrafactual(
      cf_d,
      todas,
      "cambio_contrafactual_individual_diario.png",
      "USDBRL diário observado x sem cada fator, removido individualmente (R$/US$)",
      paste(c(nota_d, fonte_padrao), collapse = "\n")
    )
  )
}
