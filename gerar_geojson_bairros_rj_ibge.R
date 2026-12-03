# gerar_geojson_bairros_ibge.R -- cria dados/bairros_niteroi.geojson direto do IBGE (malha de bairros, Censo 2022),
# sem usar o pacote geobr. Sem teste: escrito sem acesso ao R nem a lista de arquivos da pasta shp/.
# Rodar a partir da pasta do projeto (a que contem dados/).
suppressPackageStartupMessages({ library(sf); library(dplyr); library(stringr) })
options(timeout = 1200)
PASTA <- if (dir.exists("dados")) "dados" else file.path("..", "dados")
BASE  <- "https://geoftp.ibge.gov.br/organizacao_do_territorio/malhas_territoriais/malhas_de_setores_censitarios__divisoes_intramunicipais/censo_2022/bairros/shp/UF/"

# 1) Arquivo do RJ (nome conferido na pasta shp/UF/ do IBGE: RJ_bairros_CD2022.zip, ~3 MB)
alvo <- "RJ_bairros_CD2022.zip"
url <- paste0(BASE, alvo)

# 3) Baixa e le (zip -> shapefile; ou uma subpasta, caso o IBGE separe por UF em pastas)
zf <- tempfile(fileext = ".zip"); utils::download.file(url, zf, mode = "wb", quiet = FALSE, method = "libcurl")
td <- tempfile(); dir.create(td); unzip(zf, exdir = td)
shp <- list.files(td, pattern = "\\.shp$", full.names = TRUE, recursive = TRUE)[1]
b <- st_read(shp, quiet = TRUE); print(names(b))

# 4) Filtra Niteroi (codigo IBGE 3303302) e grava o GeoJSON
col_muni <- intersect(c("CD_MUN", "CD_MUNICIPIO", "CD_GEOCODM"), names(b))[1]
col_nome <- intersect(c("NM_BAIRRO", "NM_BAIRRO_", "NM_BAIR"), names(b))[1]
niteroi <- if (!is.na(col_muni)) b |> filter(as.character(.data[[col_muni]]) == "3303302") else
  b |> filter(startsWith(as.character(.data[[intersect(c("CD_BAIRRO", "CD_BAIR"), names(b))[1]]]), "3303302"))
stopifnot(nrow(niteroi) > 0)
out <- niteroi |> transmute(NM_BAIRRO = .data[[col_nome]], geometry) |>
  st_transform(4326) |> st_make_valid() |> st_simplify(preserveTopology = TRUE, dTolerance = 0.0001)
arq <- file.path(PASTA, "bairros_niteroi.geojson"); if (file.exists(arq)) file.remove(arq)
st_write(out, arq, driver = "GeoJSON", quiet = TRUE)
message("Gravado: ", arq, " (", nrow(out), " bairros)"); print(sort(out$NM_BAIRRO))
