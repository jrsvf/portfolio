# =============================================================================
# Funções usadas pelas páginas do site (gráficos, mapas, cartões) e pelo
# gerador de páginas das cadeias.
# =============================================================================

PALETA <- list(
  principal = "#1F4E79",
  destaque  = "#D9822B",
  neutro    = "#7F8C8D",
  claro     = "#EAF0F6",
  categorias = c("#1F4E79", "#D9822B", "#2E8B57", "#8E44AD", "#C0392B", "#16A085", "#B7950B", "#5D6D7E")
)

# ---------------------------------------------------------------------------
# Gerador de páginas: uma página por cadeia a partir de site/_modelos/cadeia.qmd
# ---------------------------------------------------------------------------
gerar_paginas_cadeias <- function(meta,
                                  modelo = caminho("site", "_modelos", "cadeia.qmd"),
                                  pasta  = caminho("site", "cadeias")) {
  exigir_arquivo(modelo, "site/_modelos/cadeia.qmd faz parte do repositório")
  dir.create(pasta, showWarnings = FALSE, recursive = TRUE)
  txt <- readLines(modelo, encoding = "UTF-8")
  # remove páginas de cadeias que saíram do cadeias.yml
  antigas <- setdiff(list.files(pasta, pattern = "\\.qmd$"), c("index.qmd", paste0(meta$cadeia_id, ".qmd")))
  file.remove(file.path(pasta, antigas))
  arqs <- pmap_chr(meta, function(cadeia_id, cadeia, macrossetor, descricao, nota, ...) {
    out <- txt
    out <- gsub("{{id}}", cadeia_id, out, fixed = TRUE)
    out <- gsub("{{nome}}", cadeia, out, fixed = TRUE)
    out <- gsub("{{macrossetor}}", macrossetor, out, fixed = TRUE)
    out <- gsub("{{descricao}}", gsub('"', "'", descricao), out, fixed = TRUE)
    arq <- file.path(pasta, paste0(cadeia_id, ".qmd"))
    writeLines(out, arq, useBytes = TRUE)
    arq
  })
  unname(arqs)
}

# ---------------------------------------------------------------------------
# Cartões de indicadores (HTML simples, estilizado em site/estilo.scss)
# ---------------------------------------------------------------------------
cartoes <- function(itens) {
  # itens: lista de list(rotulo, valor, nota)
  htmltools::div(class = "cartoes",
    lapply(itens, function(x) htmltools::div(class = "cartao",
      htmltools::div(class = "cartao-valor", x$valor),
      htmltools::div(class = "cartao-rotulo", x$rotulo),
      if (!is.null(x$nota)) htmltools::div(class = "cartao-nota", x$nota))))
}

lista_html <- function(frases, classe = "destaques") {
  htmltools::tags$ul(class = classe, lapply(frases, htmltools::tags$li))
}

# ---------------------------------------------------------------------------
# Gráficos (plotly direto, sem ggplotly, para controle fino e leveza)
# ---------------------------------------------------------------------------
layout_padrao <- function(p, titulo_y = NULL, titulo_x = NULL, legenda = TRUE) {
  plotly::layout(p,
    font = list(family = "Inter, Segoe UI, sans-serif", size = 13, color = "#2C3E50"),
    # título do eixo x vazio por padrão (o ano dispensa rótulo e não briga com a legenda)
    xaxis = list(title = list(text = titulo_x %||% ""), showgrid = FALSE, zeroline = FALSE, automargin = TRUE),
    yaxis = list(title = list(text = titulo_y %||% "", standoff = 8), gridcolor = "#E5E8EB", zeroline = FALSE,
                 separatethousands = TRUE, automargin = TRUE),
    # legenda acima do gráfico, alinhada à esquerda: não cobre eixo nem rótulos
    legend = list(orientation = "h", x = 0, xanchor = "left", y = 1.02, yanchor = "bottom"),
    showlegend = legenda,
    hovermode = "x unified",
    margin = list(l = 10, r = 10, t = if (legenda) 40 else 10, b = 10),
    separators = ",."
  ) %>% plotly::config(displaylogo = FALSE, locale = "pt-BR",
                       modeBarButtonsToRemove = c("lasso2d", "select2d", "autoScale2d"))
}

grafico_linhas <- function(df, x, y, cor = NULL, titulo_y = NULL, formato = ",.0f") {
  cores <- if (is.null(cor)) PALETA$principal else PALETA$categorias
  p <- plotly::plot_ly(df, x = df[[x]], y = df[[y]],
                       color = if (!is.null(cor)) df[[cor]] else NULL,
                       colors = cores, type = "scatter", mode = "lines+markers",
                       line = list(width = 2.5), marker = list(size = 5),
                       hovertemplate = paste0("%{y:", formato, "}<extra>%{fullData.name}</extra>"))
  if (is.null(cor)) p <- plotly::style(p, line = list(color = PALETA$principal, width = 2.5),
                                       marker = list(color = PALETA$principal))
  layout_padrao(p, titulo_y, legenda = !is.null(cor))
}

grafico_area_empilhada <- function(df, x, y, cor, titulo_y = NULL) {
  p <- plotly::plot_ly(df, x = df[[x]], y = df[[y]], color = df[[cor]], colors = PALETA$categorias,
                       type = "scatter", mode = "lines", stackgroup = "um",
                       hovertemplate = "%{y:,.0f}<extra>%{fullData.name}</extra>")
  layout_padrao(p, titulo_y)
}

altura_barras <- function(n) max(220, 60 + 34 * n)

grafico_barras_h <- function(df, rotulo, valor, titulo_x = NULL, cor = PALETA$principal, formato = ",.0f",
                             hover = NULL, ordenar = TRUE) {
  df$.hover <- if (is.null(hover)) df[[rotulo]] else hover
  # ordenar = FALSE mantém a ordem recebida, de cima para baixo (ex.: faixas de renda)
  df <- if (ordenar) df %>% arrange(.data[[valor]]) else df[rev(seq_len(nrow(df))), , drop = FALSE]
  p <- plotly::plot_ly(df, y = factor(df[[rotulo]], levels = df[[rotulo]]), x = df[[valor]], height = altura_barras(nrow(df)),
                       type = "bar", orientation = "h", marker = list(color = cor), customdata = df$.hover,
                       hovertemplate = paste0("%{customdata}: %{x:", formato, "}<extra></extra>"))
  layout_padrao(p, legenda = FALSE) %>%
    plotly::layout(hovermode = "closest", xaxis = list(title = list(text = titulo_x %||% ""), gridcolor = "#E5E8EB", automargin = TRUE),
                   yaxis = list(title = list(text = ""), gridcolor = NULL, automargin = TRUE),
                   margin = list(l = 10, r = 10, t = 10, b = 55))
}

# Barras horizontais com uma categoria destacada (ex.: Pernambuco entre os estados)
grafico_barras_destaque <- function(df, rotulo, valor, destaque, titulo_x = NULL, formato = ",.0f") {
  df <- df %>% arrange(.data[[valor]])
  cores <- ifelse(df[[rotulo]] == destaque, PALETA$destaque, "#9FB3C8")
  p <- plotly::plot_ly(df, y = factor(df[[rotulo]], levels = df[[rotulo]]), x = df[[valor]], height = altura_barras(nrow(df)),
                       type = "bar", orientation = "h", marker = list(color = cores),
                       hovertemplate = paste0("%{x:", formato, "}<extra></extra>"))
  layout_padrao(p, legenda = FALSE) %>%
    plotly::layout(hovermode = "closest", xaxis = list(title = list(text = titulo_x %||% ""), gridcolor = "#E5E8EB", automargin = TRUE),
                   yaxis = list(title = list(text = ""), automargin = TRUE),
                   margin = list(l = 10, r = 10, t = 10, b = 55))
}

# Tabela de variações nos cortes de tempo (10, 5, 2 anos e desde 2023)
tabela_janelas <- function(jc) {
  if (nrow(jc) == 0) return(htmltools::p("Sem dados suficientes para as comparações."))
  ordem_ind <- c("Empregos formais (PE)", "Empregos formais (Nordeste sem PE)", "Estabelecimentos (PE)",
                 "Remuneração média real (PE)", "Valor da produção real, IBGE (PE)", "Exportações em US$ (PE)")
  cols <- jc %>% distinct(ordem, rotulo) %>% arrange(ordem) %>% pull(rotulo) %>% unique()
  t <- jc %>%
    # cada fonte tem seu último ano, então o período vai na própria célula
    mutate(txt = paste0(sinal_pct(var_pct), " (", ano_ini, "-", ano_fim, ")")) %>%
    select(indicador, rotulo, txt) %>%
    pivot_wider(names_from = rotulo, values_from = txt, values_fill = "-") %>%
    select(indicador, any_of(cols)) %>%
    mutate(indicador = factor(indicador, levels = ordem_ind)) %>% arrange(indicador) %>%
    rename(Indicador = indicador)
  htmltools::HTML(knitr::kable(t, format = "html", table.attr = "class='table table-sm'"))
}

# `nucleo = TRUE` acrescenta a linha do acumulado só do núcleo produtivo (sem comércio e distribuição)
grafico_saldo_caged <- function(df, nucleo = FALSE) {
  p <- plotly::plot_ly(df, x = ~data) %>%
    plotly::add_bars(y = ~saldo, name = "Saldo do mês",
                     marker = list(color = ifelse(df$saldo >= 0, PALETA$principal, PALETA$destaque)),
                     hovertemplate = "%{y:,.0f}<extra>Saldo do mês</extra>") %>%
    plotly::add_lines(y = ~saldo_12m, name = "Acumulado em 12 meses", yaxis = "y2",
                      line = list(color = "#2C3E50", width = 2),
                      hovertemplate = "%{y:,.0f}<extra>12 meses</extra>")
  if (nucleo && "saldo_nucleo_12m" %in% names(df)) {
    p <- p %>% plotly::add_lines(y = ~saldo_nucleo_12m, name = "12 meses, só o núcleo produtivo", yaxis = "y2",
                                 line = list(color = "#2C3E50", width = 2, dash = "dot"),
                                 hovertemplate = "%{y:,.0f}<extra>12 meses, núcleo</extra>")
  }
  layout_padrao(p, "Saldo mensal") %>%
    plotly::layout(yaxis2 = list(overlaying = "y", side = "right", title = list(text = "Acumulado 12 meses"),
                                 showgrid = FALSE, automargin = TRUE, separatethousands = TRUE),
                   xaxis = list(title = list(text = "")),
                   shapes = list(list(type = "line", x0 = paste0(CORTES_PADRAO$desde, "-01-01"), x1 = paste0(CORTES_PADRAO$desde, "-01-01"),
                                      y0 = 0, y1 = 1, yref = "paper", line = list(dash = "dot", color = "#7F8C8D"))),
                   annotations = list(list(x = paste0(CORTES_PADRAO$desde, "-01-01"), y = 1, yref = "paper",
                                           text = paste("Desde", CORTES_PADRAO$desde), showarrow = FALSE,
                                           xanchor = "left", yanchor = "bottom", font = list(size = 11, color = "#7F8C8D"))))
}

# Estoque mensal de emprego com carteira (estimativa). `nucleo` é o nome da
# coluna com o estoque só do núcleo produtivo, quando houver.
grafico_estoque <- function(df, nucleo = NULL) {
  p <- plotly::plot_ly(df, x = ~data) %>%
    plotly::add_lines(y = ~estoque, name = if (is.null(nucleo)) "Empregos com carteira" else "Todos os elos",
                      line = list(color = PALETA$principal, width = 2.5), hovertemplate = "%{y:,.0f}<extra>%{fullData.name}</extra>")
  if (!is.null(nucleo)) p <- p %>% plotly::add_lines(y = df[[nucleo]], name = "Só o núcleo produtivo",
                                                     line = list(color = PALETA$destaque, width = 2.5), hovertemplate = "%{y:,.0f}<extra>%{fullData.name}</extra>")
  layout_padrao(p, "Empregos com carteira (estimativa)", legenda = !is.null(nucleo)) %>%
    plotly::layout(yaxis = list(tickformat = ",.0f"))
}

grafico_ligacoes <- function(df) {
  # Dispersão BL x FL com quadrantes (setores-chave no canto superior direito)
  # rótulo visível só nos setores destacados; os demais aparecem ao passar o mouse
  df$rotulo <- ifelse(df$na_cadeia, df$grupo_nome, "")
  p <- plotly::plot_ly(df, x = ~bl, y = ~fl, type = "scatter", mode = "markers+text",
                       text = ~rotulo, customdata = ~grupo_nome, textposition = "top center",
                       marker = list(size = 11, color = ifelse(df$na_cadeia, PALETA$destaque, "#BFC9D1"),
                                     line = list(color = "white", width = 1)),
                       textfont = list(size = 10, color = ifelse(df$na_cadeia, "#2C3E50", "#95A5A6")),
                       hovertemplate = "%{customdata}<br>Para trás: %{x:.2f}<br>Para frente: %{y:.2f}<extra></extra>")
  layout_padrao(p, "Ligação para frente", legenda = FALSE) %>%
    plotly::layout(hovermode = "closest",
                   xaxis = list(title = "Ligação para trás", gridcolor = "#E5E8EB"),
                   shapes = list(
                     list(type = "line", x0 = 1, x1 = 1, y0 = 0, y1 = 1, yref = "paper", line = list(dash = "dot", color = "#7F8C8D")),
                     list(type = "line", y0 = 1, y1 = 1, x0 = 0, x1 = 1, xref = "paper", line = list(dash = "dot", color = "#7F8C8D"))))
}

# ---------------------------------------------------------------------------
# Mapa coroplético (leaflet)
# ---------------------------------------------------------------------------
mapa_municipios <- function(malha, dados, valor, rotulo_valor, municipios, formato = function(x) fmt_num(x, 2),
                            paleta = "Blues", quebras = NULL, texto_na = "sem vínculo formal") {
  m <- malha %>% left_join(dados, by = "id_municipio")
  v <- m[[valor]]
  if (is.null(v) || !is.numeric(v) || !any(is.finite(v) & v > 0)) return(htmltools::p(class = "aviso", "Sem dados suficientes para o mapa."))
  if (is.null(quebras)) {
    pos <- v[!is.na(v) & v > 0]
    quebras <- unique(signif(stats::quantile(pos, c(0, .2, .4, .6, .8, 1), names = FALSE), 2))
    if (length(quebras) < 3) quebras <- pretty(c(0, max(pos, 1)), n = 4)
    quebras[1] <- min(quebras[1], min(pos, 0)); quebras[length(quebras)] <- max(pos, quebras[length(quebras)])
  }
  pal <- leaflet::colorBin(paleta, domain = v, bins = quebras, na.color = "#F2F3F4")
  rot <- sprintf("<strong>%s</strong><br/>%s: %s", m$name_muni, rotulo_valor,
                 ifelse(is.na(v), texto_na, formato(v))) %>% lapply(htmltools::HTML)
  # enquadra o continente: com Fernando de Noronha nos limites, o estado fica pequeno no canto do mapa
  bb <- tryCatch(as.numeric(sf::st_bbox(m[as.character(m$id_municipio) != "2605459", ])), error = function(e) NULL)
  mp <- leaflet::leaflet(m, options = leaflet::leafletOptions(zoomSnap = 0.25))
  if (length(bb) == 4 && all(is.finite(bb))) mp <- mp %>% leaflet::fitBounds(bb[1], bb[2], bb[3], bb[4])
  mp %>%
    leaflet::addPolygons(fillColor = ~pal(v), weight = 0.6, color = "white", fillOpacity = 0.85,
                         label = rot,
                         highlightOptions = leaflet::highlightOptions(weight = 2, color = "#2C3E50", bringToFront = TRUE)) %>%
    leaflet::addLegend("bottomright", pal = pal, values = v[!is.na(v) & v > 0], title = rotulo_valor,
                       labFormat = function(type, cuts, p) {
                         fim <- ifelse(is.infinite(cuts[-1]), "ou mais", paste("a", formato(cuts[-1])))
                         paste(formato(head(cuts, -1)), fim)
                       })
}

tabela <- function(df, ...) {
  DT::datatable(df, rownames = FALSE, extensions = "Buttons",
                options = list(dom = "Bfrtip", buttons = c("copy", "csv", "excel"), pageLength = 10,
                               language = list(url = "https://cdn.datatables.net/plug-ins/1.13.6/i18n/pt-BR.json")), ...)
}

# ---------------------------------------------------------------------------
# Reforma tributária por cadeia (config/reforma_cadeias.csv): como cada elo é
# tributado hoje e o que muda com IBS, CBS e Imposto Seletivo (EC 132/2023 e
# LC 214/2025). Lista curada, conferida na lei; não é simulação de carga.
# ---------------------------------------------------------------------------
EFEITO_REFORMA <- c("Favorável" = "#2E7D32", "Neutro" = "#6B7280", "Atenção" = "#B7791F", "Desfavorável" = "#C0392B")

ler_reforma <- function(arq = caminho("config", "reforma_cadeias.csv")) {
  if (!file.exists(arq)) return(tibble())
  readr::read_csv(arq, col_types = readr::cols(.default = "c"), show_col_types = FALSE) %>%
    mutate(ordem = as.integer(ordem))
}

selo_efeito <- function(e) sprintf(
  '<span style="background:%s;color:#fff;padding:1px 7px;border-radius:3px;font-size:.82em;white-space:nowrap">%s</span>',
  unname(EFEITO_REFORMA[e]), htmltools::htmlEscape(e))

tabela_reforma <- function(rf) {
  tab <- rf %>% arrange(ordem) %>%
    transmute(Elo = htmltools::htmlEscape(elo), `O quê` = htmltools::htmlEscape(produto), Hoje = htmltools::htmlEscape(hoje),
              `Com a reforma` = htmltools::htmlEscape(com_reforma), Efeito = selo_efeito(efeito),
              Base = sprintf('<a href="%s" target="_blank">%s</a>', link, htmltools::htmlEscape(base_legal)))
  knitr::kable(tab, format = "html", escape = FALSE, table.attr = "class='table table-sm'")
}

# Indicadores de exposição: quanto do núcleo produtivo vende para fora de PE e
# para o exterior (matriz NEREUS 2019), peso dos MEI entre as empresas (CNPJ)
# e número de incentivos estaduais próprios (config/regulacao_cadeias.csv).
exposicao_reforma <- function(ids, cad) {
  nc <- tryCatch(ler_base("nereus_cad", ""), error = function(e) NULL)
  qm <- tryCatch(ler_base("ql_mult", ""), error = function(e) NULL)
  arq_reg <- caminho("config", "regulacao_cadeias.csv")
  rg <- if (file.exists(arq_reg)) readr::read_csv(arq_reg, col_types = readr::cols(.default = "c"), show_col_types = FALSE) else tibble()
  out <- tibble(cadeia_id = ids)
  if (NROW(nc)) {
    nuc <- cad$elos %>% distinct(cadeia_id, elo, nucleo)
    v <- nc %>% filter(cadeia_id %in% ids) %>% left_join(nuc, by = c("cadeia_id", "elo")) %>% filter(coalesce(nucleo, TRUE)) %>%
      distinct(cadeia_id, grupo, .keep_all = TRUE) %>% group_by(cadeia_id) %>%
      summarise(fora = sum(vp * (vendas_outras_uf + vendas_exterior)) / sum(vp), exterior = sum(vp * vendas_exterior) / sum(vp), .groups = "drop")
    out <- out %>% left_join(v, by = "cadeia_id")
  }
  if (NROW(qm)) out <- out %>% left_join(qm %>% filter(cadeia_id %in% ids) %>% group_by(cadeia_id) %>%
                                           summarise(pct_mei = sum(mei, na.rm = TRUE) / sum(empresas, na.rm = TRUE), .groups = "drop"), by = "cadeia_id")
  if (NROW(rg)) out <- out %>% left_join(rg %>% filter(cadeia_id %in% ids, tipo == "Incentivo fiscal", !grepl("SUDENE", instrumento)) %>%
                                           count(cadeia_id, name = "incentivos"), by = "cadeia_id") %>% mutate(incentivos = coalesce(incentivos, 0L))
  out
}

# ---------------------------------------------------------------------------
# Reforma tributária nos municípios: receita de hoje (ISS + cota-parte do ICMS)
# contra a regra do IBS (destino do consumo e cota-parte por população), com a
# transição de 2029 a 2077 (EC 132/2023, ADCT arts. 128 e 131; LC 227/2026,
# arts. 109, 110, 114, 115, 117 e 128). É uma leitura de tendência, não previsão
# de receita: as alíquotas de referência e as leis estaduais ainda não existem.
# ---------------------------------------------------------------------------
CLASSE_REFORMA_MUN <- c("Tende a ganhar" = "#2E7D32", "Perto do atual" = "#C9CED6",
                        "Tende a perder" = "#E0A13A", "Perda forte" = "#C0392B")

# parte da receita que já segue a regra nova em cada ano: m = fatia do IBS no lugar de
# ICMS/ISS (10% a 40% de 2029 a 2032); r = parte do IBS repartida pela média histórica
retencao_ibs <- function(ano) {
  m <- ifelse(ano < 2029, 0, ifelse(ano <= 2032, (ano - 2028) / 10, 1))
  r <- ifelse(ano <= 2032, 0.80, ifelse(ano == 2033, 0.90, pmax(0, 0.90 - (ano - 2033) * 0.90 / 45)))
  r[ano > 2077] <- 0
  list(m = m, r = r)
}

# Consumo das famílias por município (local de residência): massa de rendimento domiciliar do
# Censo 2022 (tabelas 10295 e 10296) vezes a parcela gasta em consumo em cada faixa de renda per
# capita, pela POF 2017-2018 de Pernambuco (tabelas 6715, 6974 e 6977), sem o aluguel imputado.
consumo_familias <- function(censo, pof, ipca = NULL, sm = 1212) {
  defl <- 1
  if (!is.null(ipca) && all(c(2018, 2022) %in% ipca$ano)) defl <- ipca$indice[ipca$ano == 2022] / ipca$indice[ipca$ano == 2018]
  y_pof <- pof$renda_familiar / pof$tamanho_familia * defl                 # renda per capita da faixa, em R$ de 2022
  p_pof <- (pof$consumo - pof$aluguel_nao_monetario) / pof$renda_familiar   # parcela da renda gasta em consumo
  meio <- c(ate_1_4 = .125, de_1_4_a_1_2 = .375, de_1_2_a_1 = .75, de_1_a_2 = 1.5, de_2_a_3 = 2.5, de_3_a_5 = 4,
            de_5_a_10 = 7.5, de_10_a_15 = 12.5, de_15_a_20 = 17.5, mais_20 = 25) * sm
  p_meio <- stats::approx(log(y_pof), p_pof, xout = log(meio), rule = 2)$y
  n <- as.matrix(censo[, names(meio)]); n[is.na(n)] <- 0
  renda_faixas <- as.vector(n %*% meio); cons_faixas <- as.vector(n %*% (meio * p_meio))
  massa <- censo$rdpc_medio * censo$moradores * 12
  tibble(id_municipio = as.character(censo$id_municipio), massa_renda = massa,
         consumo = massa * cons_faixas / renda_faixas, propensao = cons_faixas / renda_faixas)
}

reforma_municipios <- function(pib_pop, municipios, rd = NULL, rais_secao = NULL, ipca = NULL,
                               arq_rec = caminho("config", "reforma_mun_receitas.csv"),
                               arq_pix = caminho("config", "reforma_mun_pix.csv"),
                               arq_censo = caminho("config", "reforma_mun_censo.csv"),
                               arq_pof = caminho("config", "reforma_pof_pe.csv"),
                               anos_cenario = 2029:2033, peso_loja = 0.5, fonte = c("censo", "pix")) {
  fonte <- match.arg(fonte)
  if (!file.exists(arq_rec)) return(tibble())
  # médias anuais de ISS e cota-parte do ICMS por município, já corrigidas até o último ano
  # pela variação nominal do total do estado (art. 115 da LC 227/2026 usa a nacional)
  base <- readr::read_csv(arq_rec, col_types = "cddii") %>%
    mutate(iss = coalesce(iss, 0), cota = coalesce(cota, 0), receita = iss + cota) %>% filter(receita > 0)
  pix <- if (file.exists(arq_pix)) readr::read_csv(arq_pix, col_types = "cdd") else tibble(id_municipio = character(), pix_pf = numeric(), pix_pj_recebido = numeric())
  # onde a compra acontece: emprego formal em comércio e serviços às famílias (RAIS, seções G, I, R e S)
  loja <- if (!is.null(rais_secao) && NROW(rais_secao)) rais_secao %>% filter(ano == max(ano), secao %in% c("G", "I", "R", "S")) %>%
    group_by(id_municipio = as.character(id_municipio)) %>% summarise(emp_loja = sum(emprego, na.rm = TRUE), .groups = "drop") else
    tibble(id_municipio = character(), emp_loja = numeric())
  casa <- if (file.exists(arq_censo) && file.exists(arq_pof)) {
    consumo_familias(readr::read_csv(arq_censo, na = c("", "-"), col_types = readr::cols(id_municipio = "c", .default = "d")),
                     readr::read_csv(arq_pof, show_col_types = FALSE), ipca)
  } else tibble(id_municipio = character(), consumo = numeric())
  pop <- pib_pop %>% filter(!is.na(populacao)) %>% filter(ano == max(ano)) %>%
    transmute(id_municipio = as.character(id_municipio), populacao, ano_pop = ano,
              ind = if ("va_industria" %in% names(pib_pop)) va_industria / pib else NA_real_)
  d <- base %>% inner_join(pop, by = "id_municipio") %>% left_join(pix, by = "id_municipio") %>%
    left_join(casa, by = "id_municipio") %>% left_join(loja, by = "id_municipio") %>% mutate(emp_loja = coalesce(emp_loja, 0))
  d <- if (fonte == "censo") filter(d, !is.na(consumo)) else filter(d, !is.na(pix_pf), !is.na(pix_pj_recebido))
  alfa <- sum(d$iss) / sum(d$receita)   # peso do imposto municipal próprio no total
  n <- nrow(d)
  d <- d %>% mutate(
    s_hoje = receita / sum(receita),
    # destino do consumo (LC 214, art. 11): bem e serviço presencial ficam onde está a loja ou o prestador;
    # serviço remoto e entrega, no domicílio de quem compra. Parte pelo consumo de quem mora (Censo x POF)
    # e parte pela localização do comércio e dos serviços às famílias (RAIS). Com fonte = "pix", a versão antiga.
    s_casa = if (fonte == "censo") consumo / sum(consumo) else pix_pf / sum(pix_pf),
    s_loja = if (fonte == "censo") emp_loja / sum(emp_loja) else pix_pj_recebido / sum(pix_pj_recebido),
    s_consumo = (1 - peso_loja) * s_casa + peso_loja * s_loja,
    s_cota = 0.95 * populacao / sum(populacao) + 0.05 / n,   # 80% pop + 15% educ./ambiente (a definir, aqui por pop.) + 5% iguais
    s_novo = alfa * s_consumo + (1 - alfa) * s_cota,
    indice = s_novo / s_hoje,
    classe = cut(indice, c(-Inf, 0.6, 0.9, 1.1, Inf), labels = c("Perda forte", "Tende a perder", "Perto do atual", "Tende a ganhar")),
    classe = as.character(classe),
    rpc_hoje = receita / populacao,
    peso_iss = iss / receita)
  for (a in anos_cenario) {
    p <- retencao_ibs(a)
    d[[paste0("v", a)]] <- p$m * (1 - p$r) * (d$indice - 1)   # variação da receita frente à regra de hoje
  }
  d <- d %>% mutate(municipio = municipios$municipio[match(id_municipio, as.character(municipios$id_municipio))])
  if (!is.null(rd)) d <- d %>% left_join(rd %>% mutate(id_municipio = as.character(id_municipio)), by = "id_municipio")
  attr(d, "alfa") <- alfa
  attr(d, "peso_loja") <- peso_loja
  attr(d, "fonte") <- fonte
  attr(d, "anos_rec") <- c(min(base$ano_ini), max(base$ano_fim))
  d
}

# Mapa da tendência por município. Com uma lista de resultados (sensibilidade), cada forma de medir
# o destino vira uma camada e o leitor troca no seletor do mapa.
mapa_reforma_mun <- function(malha, d) {
  lista <- if (is.data.frame(d)) list("Tendência" = d) else d
  base <- malha %>% mutate(id_municipio = as.character(id_municipio)) %>% filter(id_municipio != "2605459")
  pal <- leaflet::colorFactor(unname(CLASSE_REFORMA_MUN), levels = names(CLASSE_REFORMA_MUN), na.color = "#F2F3F4")
  bb <- as.numeric(sf::st_bbox(base))
  mp <- leaflet::leaflet(options = leaflet::leafletOptions(zoomSnap = 0.25)) %>% leaflet::fitBounds(bb[1], bb[2], bb[3], bb[4])
  for (g in names(lista)) {
    m <- base %>% left_join(lista[[g]], by = "id_municipio")
    v33 <- 100 * m$v2033
    rot <- sprintf("<strong>%s</strong><br/>Tendência depois de 2033: %s<br/>Em 2033: %s%s%% frente à regra de hoje<br/>Hoje: R$ %s por habitante<br/><span style='color:#7F8C8D'>%s</span>",
                   m$municipio, ifelse(is.na(m$classe), "sem dados", tolower(m$classe)), ifelse(v33 >= 0, "+", ""),
                   fmt_num(v33, 1), fmt_num(m$rpc_hoje, 0), g) %>% lapply(htmltools::HTML)
    mp <- mp %>% leaflet::addPolygons(data = m, group = g, fillColor = pal(m$classe), weight = 0.6, color = "white", fillOpacity = 0.9,
                                      label = rot, highlightOptions = leaflet::highlightOptions(weight = 2, color = "#2C3E50", bringToFront = TRUE))
  }
  mp <- mp %>% leaflet::addLegend("bottomright", colors = unname(rev(CLASSE_REFORMA_MUN)), labels = rev(names(CLASSE_REFORMA_MUN)),
                                  title = "Tendência depois de 2033", opacity = 0.9)
  if (length(lista) > 1) mp <- mp %>% leaflet::addLayersControl(baseGroups = names(lista), position = "topright",
                                                                options = leaflet::layersControlOptions(collapsed = FALSE))
  mp
}
