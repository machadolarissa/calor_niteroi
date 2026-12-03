# =====================================================================
# gerar_bairros_renda.R
# Preenche renda_mediana (R$) por bairro em dados/bairros_vulnerabilidade.csv com a MEDIANA do
# rendimento da pessoa responsavel pelo domicilio (Censo 2022, IBGE, divulgado em 2026-05).
# Fonte: .../Censo_Demografico_2022/Agregados_por_Setores_Censitarios_Rendimento_do_Responsavel/
#        (arquivo Agregados_por_bairros_renda_responsavel_BR_*_csv.zip + dicionario_de_dados_renda_responsavel_*.xlsx)
# Atencao: e a renda do RESPONSAVEL, nao a per capita. Sem teste (escrito sem acesso aos arquivos do IBGE).
# O script lista as variaveis do dicionario, grava dados/candidatas_renda.csv e so segue se achar a mediana em R$.
# =====================================================================
suppressPackageStartupMessages({ library(readr); library(dplyr); library(stringr); library(readxl) })
PASTA <- "dados"
BASE <- "https://ftp.ibge.gov.br/Censos/Censo_Demografico_2022/Agregados_por_Setores_Censitarios_Rendimento_do_Responsavel/"
options(timeout = 600)
vul <- read_csv(file.path(PASTA, "bairros_vulnerabilidade.csv"), show_col_types = FALSE)
idx <- function(u) { h <- paste(readLines(u, warn = FALSE, encoding = "UTF-8"), collapse = "\n"); str_match_all(h, 'href="([^"]+)"')[[1]][, 2] }
arq <- idx(BASE)
zip_b <- tail(sort(arq[str_detect(arq, "bairros_renda_responsavel.*csv\\.zip$")]), 1)
dic_n <- tail(sort(arq[str_detect(arq, "dicionario_de_dados_renda.*\\.xlsx$")]), 1)
stopifnot(length(zip_b) == 1, length(dic_n) == 1)
message("Arquivo: ", zip_b, " | dicionario: ", dic_n)

dic_f <- tempfile(fileext = ".xlsx"); download.file(paste0(BASE, dic_n), dic_f, mode = "wb", quiet = TRUE)
dic <- bind_rows(lapply(excel_sheets(dic_f), function(s) tryCatch(read_excel(dic_f, sheet = s, col_types = "text"), error = function(e) NULL)))
linhas <- apply(dic, 1, function(r) paste(r[!is.na(r)], collapse = " | "))
cand <- tibble(codigo = str_extract(linhas, "V\\d{4,5}"), descricao = linhas) |> filter(!is.na(codigo))
cat("\n=== Variaveis do dicionario de renda do responsavel ===\n"); print(cand, n = 40, width = 220)
write_csv(cand, file.path(PASTA, "candidatas_renda.csv"))

# mediana em R$ (exclui as em salarios minimos)
# o dicionario escreve "mediano" (V06006); aceita "median" para pegar as duas grafias
med <- cand |> filter(str_detect(descricao, regex("median", ignore_case = TRUE)),
                      !str_detect(descricao, regex("sal[aá]rio", ignore_case = TRUE)))
if (nrow(med) != 1) stop("Esperava 1 variavel de mediana em R$ (achei ", nrow(med), "). Veja dados/candidatas_renda.csv.", call. = FALSE)
VAR_RENDA <- med$codigo; message("Usando ", VAR_RENDA, ": ", med$descricao)

zf <- tempfile(fileext = ".zip"); download.file(paste0(BASE, zip_b), zf, mode = "wb", quiet = TRUE, method = "libcurl")
td <- tempfile(); dir.create(td); unzip(zf, exdir = td)
f <- list.files(td, pattern = "\\.csv$", full.names = TRUE, recursive = TRUE)[1]
enc <- guess_encoding(f, n_max = 5000)$encoding[1]
x <- read_delim(f, delim = ";", locale = locale(decimal_mark = ",", encoding = enc), col_types = cols(.default = col_character()), show_col_types = FALSE) |>
  filter(startsWith(as.character(CD_BAIRRO), "3303302"))
stopifnot(VAR_RENDA %in% names(x), nrow(x) > 0)
num <- function(v) suppressWarnings(as.numeric(str_replace(v, ",", ".")))   # "X" (sigilo) vira NA
renda <- x |> transmute(bairro = NM_BAIRRO, renda_nova = num(.data[[VAR_RENDA]]))
vul <- vul |> left_join(renda, by = "bairro") |> mutate(renda_mediana = coalesce(renda_nova, renda_mediana)) |> select(-renda_nova)
write_csv(vul, file.path(PASTA, "bairros_vulnerabilidade.csv"), na = "")
message("renda_mediana preenchida para ", sum(!is.na(vul$renda_mediana)), " de ", nrow(vul), " bairros")
print(summary(vul$renda_mediana))
