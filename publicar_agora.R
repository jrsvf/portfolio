# Atualiza e publica o portfólio em segundo plano.
# Abra este arquivo no RStudio e clique em "Source" (ou Ctrl+Shift+S).
P <- "C:/Users/jose.vercosa/OneDrive - adepe.pe.gov.br/\u00c1rea de Trabalho/07_Pessoal/Escrita e Portf\u00f3lio/portfolio-jrsvf"
setwd(P)
# mensagem do commit no GitHub: troque a cada atualização
MENSAGEM <- "Reforma nos municipios: consumo pelo Censo 2022 e POF, com sensibilidade"   # sem acentos (vai pela linha de comando)
if (!nzchar(Sys.getenv("GITHUB_PAT"))) Sys.setenv(GITHUB_PAT = rstudioapi::askForPassword("Token do GitHub"))
# rodada completa (sem PORTFOLIO_ALVOS): entram a matriz NEREUS e os QLs de empresas, exportações e produção
Sys.setenv(PORTFOLIO_PROJETO = normalizePath(P, winslash = "/"), PASTA_PROJETO = normalizePath(P, winslash = "/"), PORTFOLIO_ALVOS = "")
# refaz sempre as saídas em arquivo (páginas das cadeias, bases e JSON do site): são rápidas e
# garantem que nada fique apontando para outra pasta
targets::tar_invalidate(tidyselect::any_of(c("saida_rds", "saida_diag", "saida_csv", "paginas_cadeias", "saida_raiox", "saida_territorio")))
log <- file.path(P, "log_publicar.log")
system2(file.path(R.home("bin"), "Rscript.exe"),
        c("-e", shQuote(paste0(
          "source(file.path(Sys.getenv('PORTFOLIO_PROJETO'), 'R', 'rodar_local.R')); executar_local(); ",
          "source(file.path(Sys.getenv('PORTFOLIO_PROJETO'), 'R', 'publicar_github.R'), encoding = 'UTF-8'); ",
          "publicar_github(mensagem = '", gsub("'", " ", MENSAGEM), "')"))),
        stdout = log, stderr = log, wait = FALSE)
message("Rodando em segundo plano (uns 40 minutos). Para acompanhar: file.info(log)$size")
