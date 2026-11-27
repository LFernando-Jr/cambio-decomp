# Decomposição do câmbio e diferencial de juros

Pipeline em `targets` para dois usos:

-   **Produto (mensal):** o que explicou o USDBRL. Separa dólar global, EM comum e Brasil, e mostra o contrafactual sem cada fator (mensal e diário). Também gera os gráficos de diferencial de juros Brasil x EUA.
-   **Pesquisa:** juros, risco e câmbio. Testa se o diferencial explica o câmbio além do dólar e do risco-país, se real e inflação esperada pesam diferente, se houve quebra de regime e se o resultado depende da agregação. Inclui um SVAR com restrição de sinal.

## Estrutura

```         
_targets.R          pipeline e parâmetros
R/00_utils.R        paleta, temas, salvar(), mensalizar(), dlog(), nw()
R/01_coleta.R       coleta (BCB, B3/rb3, FRED, IBGE, BCRP, Ipeadata) + checar_defasagem()
R/02_bases.R        df do diferencial, base mensal da pesquisa, base da decomposição
R/03_modelo.R       decomposição, acumulado, contrafactuais e checagens
R/04_produtos.R     gráficos do produto
R/05_pesquisa.R     regressões, betas móveis, quebras, robustez à agregação, SVAR
```

Os arquivos de `R/` são carregados em ordem alfabética, por isso têm prefixo numérico.

## Configuração (uma vez)

1.  Copie `.Renviron.example` para `.Renviron` e preencha `FRED_API_KEY`. Reinicie o R.
2.  Instale os pacotes:

``` r
install.packages(c("targets", "tidyverse", "fredr", "rbcb", "sidrar", "GetBCBData",
                   "ipeadatar", "rb3", "bizdays", "jsonlite", "zoo", "slider",
                   "sandwich", "lmtest", "car", "strucchange"))
```

3.  Abra o projeto com a pasta como diretório de trabalho.

A primeira execução baixa a curva PRE da B3 de fim de mês desde 2003, além dos pregões do último ano para o contrafactual diário. Leva alguns minutos e fica salva em `rb3-cache/`. As falhas de download em 24/12 e 31/12 são esperadas, porque nesses dias não há pregão.

## Uso

``` r
library(targets)
tar_make()                          # tudo
tar_make(starts_with("prod_"))      # só o produto (e o que ele precisa)

tar_read(acumulado_12m)             # cascata em números
tar_read(dec)$parcela_var           # parcela da variância por fator
tar_read(chk_cf)                    # consistência diário x mensal e betas por frequência
tar_read(pq_regressoes)$tabela
tar_read(pq_quebras)$sup_wald$resumo
tar_read(pq_agregacao)$coefs
tar_visnetwork()                    # grafo do pipeline
```

Os targets de coleta usam `cue = "always"`: rodam a cada `tar_make()`. O restante só roda de novo se o dado mudou. Os gráficos são salvos em `graficos/`.

## Checklist mensal

1.  **`tar_make()`.** Se alguma série diária estiver parada há mais de 15 dias, `montar_mens()` para com erro e diz qual.
2.  **`tar_read(defasagem_mensal)`.** É só aviso. Atrasos de 1 a 2 meses no EMBIG, CPI, PCE e commodities são normais.
3.  **`tar_read(chk_cf)`:**
    -   `max_dif` deve ser praticamente zero, porque o diário tem de bater com o mensal nos fins de mês.
    -   Compare o β semanal com o mensal. Se o semanal ficar bem abaixo, o contrafactual diário exagera o efeito dentro do mês.
4.  **Rodapé dos gráficos:** confira até que data vai o parcial e quais meses estão sem EMBIG.

## Metodologia (resumo)

**Decomposição.** Ortogonalização sequencial, nesta ordem:

1.  dólar contra moedas desenvolvidas (`DTWEXAFEGS`);
2.  EM comum (MXN, ZAR, KRW, INR), sem a parte explicada pelo DXY;
3.  risco-país (EMBIG), sem a parte explicada pelos anteriores;
4.  diferencial (swap 360 − DGS1), sem a parte explicada pelos anteriores;
5.  resíduo = Brasil idiossincrático.

As contribuições são β × fator, com o DXY em desvio da média. A "tendência" é a depreciação média histórica (\~0,35% a.m.). O componente Brasil é medido em relação a essa tendência. A ordem dos fatores é uma hipótese e é contabilidade, não causalidade.

**Contrafactual.** É o câmbio observado descontada a contribuição acumulada de um fator desde a âncora, um fator de cada vez. No DXY, a versão é "parado" (Δ = 0).

O diário aplica os coeficientes mensais às variações acumuladas; por linearidade, bate com o mensal nos fins de mês. O risco-país não tem dado diário: a variação mensal é distribuída igualmente pelos pregões do mês.

**Dados.** - Swap DI x pré 360: curva PRE da B3, em fim de mês. A série do Ipeadata é média mensal e parou em nov/2025; serve só de checagem e de reserva. - EMBIG Brasil: BCRP, em **média** mensal, publicado com cerca de 2 meses de atraso. Meses sem EMBIG ficam imputados: o fator de risco-país é zero e o risco vai para o componente Brasil.

## Limitações conhecidas

-   **O EMBIG é o elo fraco.** Ele é média mensal enquanto o resto é fim de mês, e chega com atraso. Uma fonte de CDS 5 anos em fim de mês melhoraria a decomposição e a pesquisa.
-   **A cesta EM pesa Ásia,** porque o H.10 não tem CLP nem COP.
-   **O H.10/FRED sai com cerca de uma semana de atraso.** O parcial do mês vai até a última data comum a todas as séries.
-   **SVAR:** só o componente de dólar global é confiável. O choque "monetário" não é política monetária identificada, porque a aceitação das rotações fica em \~95%. Para isso, falta o proxy-SVAR com a surpresa do Copom.

## Pesquisa: estado atual

Com o swap da B3 em fim de mês:

-   **Desde \~2015, o diferencial passa a importar além do dólar e do EMBI,** com sinal de risco: curva subindo, BRL depreciando. O β por regime é \~0 até 2015 e \~1,6 depois.
-   **A quebra é estatisticamente detectável,** com sup-Wald só no β do diferencial e p ≈ 0,04.
-   **Real e inflação esperada:** não se rejeita que tenham o mesmo β.
-   **Pendente:** a robustez à agregação (`pq_agregacao`). Se o resultado sumir com tudo em média mensal, era o EMBI mal medido.
-   **Próximo passo:** proxy-SVAR com a surpresa do Copom, medida pela variação do DI curto no dia da decisão.

Fora deste projeto: a atribuição contábil com controles (redundante com a decomposição) e o script de teste antigo, que foi absorvido pelas funções de `05_pesquisa.R`.