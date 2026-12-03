# =====================================================================
# gerar_bairros_arborizacao.R
# Preenche moradores_arborizacao_pct em dados/bairros_vulnerabilidade.csv:
# % dos moradores (em setores urbanos pesquisados) cujo trecho de via tem pelo menos 1 arvore.
# Censo 2022, Pesquisa Urbanistica do Entorno dos Domicilios (IBGE). Variaveis conferidas no dicionario:
#   V05230 sem arvores | V05231 de 1 a 2 | V05232 de 3 a 4 | V05233 5 ou mais | V05234 saltado (sem informacao, fora da conta)
# Pct = (V05231+V05232+V05233) / (V05230+V05231+V05232+V05233).
# E um indicador proximo: mede arvores na via (observacao), NAO a cobertura de copa do bairro. Sem teste.
# =====================================================================
suppressPackageStartupMessages({ library(readr); library(dplyr); library(stringr) })
PASTA <- "dados"; options(timeout = 600)
BASE <- "https://ftp.ibge.gov.br/Censos/Censo_Demografico_2022/Agregados_por_Setores_Censitarios_Caracteristicas_urbanisticas_do_entorno_dos_domicilios/"
SEM <- "V05230"; COM <- c("V05231", "V05232", "V05233")
vul <- read_csv(file.path(PASTA, "bairros_vulnerabilidade.csv"), show_col_types = FALSE)
idx <- function(u) { h <- paste(readLines(u, warn = FALSE, encoding = "UTF-8"), collapse = "\n"); str_match_all(h, 'href="([^"]+)"')[[1]][, 2] }
pasta_b <- paste0(BASE, "Agregados_por_Bairro_csv/")
zips <- idx(pasta_b); zips <- zips[str_detect(zips, "\\.zip$")]; print(zips)
# unzip falha no Windows com nomes acentuados dentro do zip; cai para o tar do Windows
descompactar <- function(zf, dest) {
  ok <- tryCatch({ unzip(zf, exdir = dest); length(list.files(dest, recursive = TRUE)) > 0 }, error = function(e) FALSE)
  if (!ok) system2("tar", c("-xf", shQuote(zf), "-C", shQuote(dest)))
  list.files(dest, pattern = "\\.csv$", full.names = TRUE, recursive = TRUE)[1]
}
num <- function(v) suppressWarnings(as.numeric(str_replace(v, ",", ".")))
res <- NULL
for (z in zips) {
  zf <- tempfile(fileext = ".zip"); download.file(paste0(pasta_b, z), zf, mode = "wb", quiet = TRUE, method = "libcurl")
  t2 <- tempfile(); dir.create(t2); f <- descompactar(zf, t2)
  enc <- guess_encoding(f, n_max = 5000)$encoding[1]
  x <- read_delim(f, delim = ";", locale = locale(decimal_mark = ",", encoding = enc), col_types = cols(.default = col_character()), show_col_types = FALSE)
  if (all(c(SEM, COM) %in% names(x))) {
    message("Usando ", z)
    x <- x |> filter(startsWith(as.character(CD_BAIRRO), "3303302"))
    res <- x |> transmute(bairro = NM_BAIRRO, sem = num(.data[[SEM]]),
                          com = rowSums(across(all_of(COM), num), na.rm = FALSE)) |>
      mutate(moradores_novo = round(100 * com / (com + sem), 1)) |> select(bairro, moradores_novo)
    break
  }
}
if (is.null(res)) stop("Nenhum arquivo de bairro do entorno contem as colunas ", SEM, ", ", paste(COM, collapse = ", "), call. = FALSE)
vul <- vul |> left_join(res, by = "bairro") |>
  mutate(moradores_arborizacao_pct = coalesce(moradores_novo, if ("moradores_arborizacao_pct" %in% names(vul)) moradores_arborizacao_pct else NA_real_)) |>
  select(-moradores_novo)
write_csv(vul, file.path(PASTA, "bairros_vulnerabilidade.csv"), na = "")
message("moradores_arborizacao_pct preenchido para ", sum(!is.na(vul$moradores_arborizacao_pct)), " de ", nrow(vul), " bairros")
print(summary(vul$moradores_arborizacao_pct))
