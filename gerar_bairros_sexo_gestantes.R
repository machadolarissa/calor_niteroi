# =====================================================================
# gerar_bairros_sexo_gestantes.R
# Acrescenta ao dados/bairros_vulnerabilidade.csv duas colunas descritivas por bairro:
#   pop_feminina_pct : % de mulheres (Censo 2022, agregados por bairro)
#   gestantes_n      : numero de gestantes (NAO vem do Censo; ver abaixo)
# Nao entram no indice de prioridade. Sem teste (escrito sem acesso aos arquivos do IBGE).
#
# 1) Mulheres (%): o Censo traz sexo por bairro apenas em cruzamentos (ex.: cor ou raca x sexo) ou nas
#    variaveis de demografia. Rode uma vez com VAR_FEM <- NULL: o script lista as candidatas do dicionario.
#    Confira, preencha VAR_FEM (todas as colunas "do sexo feminino" que somam as mulheres) e rode de novo.
# 2) Gestantes: o Censo nao investiga gravidez. Fontes possiveis: e-SUS PEC (gestantes acompanhadas na
#    atencao primaria, por territorio) ou SINASC (nascidos vivos por bairro de residencia, como aproximacao).
#    Salve um CSV com colunas bairro,gestantes_n em dados/bairros_gestantes.csv (nomes iguais aos do Censo).
#    Contagens menores que 5 devem ser suprimidas (LGPD).
# Uso: rodar da pasta do projeto, depois de gerar_bairros_censo.R.
# =====================================================================
VAR_FEM <- "V01008"   # Demografia | Sexo feminino | Pessoas (conferido no dicionario do IBGE)
suppressPackageStartupMessages({ library(readr); library(dplyr); library(stringr); library(readxl) })
PASTA <- "dados"; BASE <- "https://ftp.ibge.gov.br/Censos/Censo_Demografico_2022/Agregados_por_Setores_Censitarios/"
vul <- read_csv(file.path(PASTA, "bairros_vulnerabilidade.csv"), show_col_types = FALSE)
apoio <- read_csv(file.path(PASTA, "bairros_censo2022_apoio.csv"), show_col_types = FALSE)

if (is.null(VAR_FEM)) {
  h <- paste(readLines(BASE, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  l <- str_match_all(h, 'href="([^"]+)"')[[1]][, 2]; l <- l[str_detect(l, "dicionario_de_dados.*\\.xlsx$")]
  dic_f <- tempfile(fileext = ".xlsx"); download.file(paste0(BASE, tail(sort(l), 1)), dic_f, mode = "wb", quiet = TRUE)
  dic <- bind_rows(lapply(excel_sheets(dic_f), function(s) tryCatch(read_excel(dic_f, sheet = s, col_types = "text"), error = function(e) NULL)))
  linhas <- apply(dic, 1, function(r) paste(r[!is.na(r)], collapse = " | "))
  cand <- tibble(codigo = str_extract(linhas, "V\\d{4,5}"), descricao = linhas) |>
    mutate(num = suppressWarnings(as.integer(str_sub(codigo, 2)))) |>
    # so variaveis de PESSOAS: demografia (V01006-V01041) e cor ou raca (V01317-V01411); exclui as de domicilio
    filter(!is.na(num), (num >= 1006 & num <= 1223) | (num >= 1317 & num <= 1411), !str_detect(descricao, regex("falecid|mortalidade", ignore_case = TRUE)), str_detect(descricao, regex("feminino|mulher|sexo", ignore_case = TRUE)))
  cat("\n=== Candidatas a 'sexo feminino' (CONFERIR) ===\n"); print(cand |> select(codigo, descricao), n = 120, width = 220)
  dir.create(PASTA, showWarnings = FALSE); write_csv(cand |> select(codigo, descricao), file.path(PASTA, "candidatas_sexo_feminino.csv"))
  cat("\nPreencha VAR_FEM com os codigos que somam as mulheres (sem repetir cruzamentos) e rode de novo.\n")
} else {
  # Procura, entre os arquivos de bairro do IBGE, o que contem as colunas de VAR_FEM
  pasta_csv <- paste0(BASE, "Agregados_por_Bairro_csv/")
  h <- paste(readLines(pasta_csv, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  zips <- str_match_all(h, 'href="([^"]+\\.zip)"')[[1]][, 2]
  ler_zip_csv <- function(url) {
    zf <- tempfile(fileext = ".zip"); download.file(url, zf, mode = "wb", quiet = TRUE, method = "libcurl")
    td <- tempfile(); dir.create(td); unzip(zf, exdir = td)
    arq <- list.files(td, pattern = "\\.csv$", full.names = TRUE, recursive = TRUE)[1]
    enc <- guess_encoding(arq, n_max = 5000)$encoding[1]
    read_delim(arq, delim = ";", locale = locale(decimal_mark = ",", encoding = enc),
               col_types = cols(.default = col_character()), show_col_types = FALSE)
  }
  num <- function(x) suppressWarnings(as.numeric(str_replace(x, ",", ".")))
  fem <- NULL
  for (z in zips) {
    x <- ler_zip_csv(paste0(pasta_csv, z)) |> filter(startsWith(as.character(CD_BAIRRO), "3303302"))
    if (all(VAR_FEM %in% names(x))) {
      fem <- x |> transmute(bairro = NM_BAIRRO, n_fem = rowSums(across(all_of(VAR_FEM), num), na.rm = FALSE)); break
    }
  }
  if (is.null(fem)) stop("Nenhum arquivo de bairro contem todas as variaveis de VAR_FEM; confira os codigos.", call. = FALSE)
  vul <- vul |> select(-any_of("pop_feminina_pct")) |>
    left_join(fem |> inner_join(apoio |> select(bairro, pop_total), by = "bairro") |>
                transmute(bairro, pop_feminina_pct = round(100 * n_fem / pop_total, 1)), by = "bairro")
  write_csv(vul, file.path(PASTA, "bairros_vulnerabilidade.csv"), na = "")
  message("pop_feminina_pct gravado para ", sum(!is.na(vul$pop_feminina_pct)), " bairros")
}
if (file.exists(file.path(PASTA, "bairros_gestantes.csv"))) {
  g <- read_csv(file.path(PASTA, "bairros_gestantes.csv"), show_col_types = FALSE) |> select(bairro, gestantes_n)
  vul <- vul |> select(-any_of("gestantes_n")) |> left_join(g, by = "bairro")
  write_csv(vul, file.path(PASTA, "bairros_vulnerabilidade.csv"), na = "")
  message("gestantes_n gravado para ", sum(!is.na(vul$gestantes_n)), " bairros")
}
