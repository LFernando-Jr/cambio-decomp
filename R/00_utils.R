# Utilidades: paleta, tema, gráficos e transformações --------------------

fonte_padrao = "Elaboração própria com dados de BCB, IBGE, B3, BCRP e FRED"

pal = c(
  pessego = "#FFD7C0",
  salmao = "#EC8D6A",
  coral = "#CB6451",
  terra = "#8D3C2E",
  cafe = "#5B2F27",
  gelo = "#F4F4F4",
  cinza_claro = "#D9D9D9",
  cinza = "#929292",
  grafite = "#3C3C3D",
  preto = "#161616"
)

# Cores dos componentes da decomposição (barras, cascata e contrafactuais)
cores_decomp = c(
  "Dólar global (DXY)" = pal[["terra"]],
  "EM comum" = pal[["grafite"]],
  "Risco-país (EMBI)" = pal[["salmao"]],
  "Risco doméstico" = pal[["salmao"]],
  "Diferencial de juros" = pal[["cinza"]],
  "Monetário" = pal[["cinza"]],
  "Outros domésticos" = pal[["coral"]],
  "Brasil idiossincrático" = pal[["coral"]],
  "Tendência (média)" = pal[["cinza_claro"]]
)

tema_base = function(caption = fonte_padrao) {
  list(
    theme_bw(),
    theme(
      panel.grid.minor = element_blank(),
      axis.line = element_line(colour = pal[["preto"]]),
      legend.title = element_blank(),
      legend.position = "bottom",
      axis.title = element_blank(),
      strip.background = element_blank()
    ),
    labs(caption = caption)
  )
}

# Tema com eixo de datas. mensal = TRUE: um rótulo por mês, na vertical.
tema_user = function(caption = fonte_padrao, mensal = FALSE) {
  eixo = if (mensal) {
    list(
      scale_x_date(
        date_labels = "%b/%y",
        breaks = "1 month",
        expand = expansion(mult = c(.01, .02))
      ),
      theme(axis.text.x = element_text(angle = 90, vjust = .5, hjust = 1))
    )
  } else {
    list(scale_x_date(
      expand = expansion(mult = c(0, .02)),
      date_labels = "%Y",
      breaks = "2 years"
    ))
  }
  c(tema_base(caption), eixo)
}

# Salva e devolve o caminho (targets com format = "file")
salvar = function(
  g,
  arquivo,
  dir = "output",
  width = 4800,
  height = 2160,
  dpi = 576
) {
  dir.create(dir, showWarnings = FALSE)
  caminho = file.path(dir, arquivo)
  ggsave(caminho, g, width = width, height = height, units = "px", dpi = dpi)
  caminho
}

# Diária -> mensal: ÚLTIMA observação de cada mês, datada no dia 1
mensalizar = function(d, col) {
  d %>%
    mutate(mes = lubridate::floor_date(date, "month")) %>%
    slice_max(date, n = 1, by = mes, with_ties = FALSE) %>%
    transmute(date = mes, !!col := .data[[col]])
}

# Diária -> mensal: MÉDIA do mês, datada no dia 1
media_mensal = function(d, col) {
  d %>%
    mutate(date = lubridate::floor_date(date, "month")) %>%
    summarise(!!col := mean(.data[[col]], na.rm = TRUE), .by = date)
}

dlog = function(x) 100 * (log(x) - dplyr::lag(log(x)))

# Fisher: taxa real a partir de nominal e inflação (ambos em %)
deflacionar = function(i, pi) ((1 + i / 100) / (1 + pi / 100) - 1) * 100

# Newey-West com ajuste de amostra pequena
nw = function(m, lag = NULL, ...) {
  sandwich::NeweyWest(m, lag = lag, prewhite = FALSE, adjust = TRUE)
}
