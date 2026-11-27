# Setup ------------------------------------------------------------------

source("renv/activate.R")

options(rb3.cachedir = file.path(getwd(), "data", "rb3-cache"))

# Pacotes ----------------------------------------------------------------

pacotes = c(
  "conflicted",
  "targets",
  "tidyverse",
  "fredr",
  "rbcb",
  "sidrar",
  "GetBCBData",
  "ipeadatar",
  "rb3",
  "bizdays",
  "jsonlite",
  "zoo",
  "slider",
  "sandwich",
  "lmtest",
  "car",
  "strucchange"
)

# Carregar cada pacote --------------------------------------------------

lapply(pacotes, library, character.only = TRUE)

rm(pacotes)

# Conflitos -------------------------------------------------------------

conflict_prefer("filter", "dplyr")
conflict_prefer("lag", "dplyr")
conflict_prefer("select", "dplyr")

# Seja bem-vindo! -------------------------------------------------------

message(paste(
  "Conflitos resolvidos.",
  "Ambiente pronto.",
  "Bem-vindo ao projeto 'cambio-decomp'!",
  sep = " "
))
