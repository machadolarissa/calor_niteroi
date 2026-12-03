# climasus_pipeline.R -- usa o pacote climasus4r (https://climasus.github.io) FORA do painel.
# Gera arquivos em dados/ que o painel pode ler. Rodar localmente; nao e chamado pelo app.R.
# ATENCAO: escrito a partir do catalogo de funcoes do README do climasus4r v1.0.1, SEM teste em R.
# Argumentos que divergem entre versoes (ex.: time_unit x by/unit) estao marcados com [CONFERIR].
# Instalacao: remotes::install_github("ByMaxAnjos/climasus4r")
suppressPackageStartupMessages({ library(climasus4r); library(dplyr); library(readr) })

MUN_NOME <- "Niteroi"; COD6 <- "330330"; UF <- "RJ"
ANOS <- 2018:2025
PASTA <- if (dir.exists("dados")) "dados" else file.path("..", "dados")
dir.create(PASTA, showWarnings = FALSE)
passo <- function(...) message(format(Sys.time(), "%H:%M:%S"), " ", ...)

# 1) Desfechos por grupo de CID (mesmos grupos de cid_calor.R) -------------------------
# [CONFERIR] disease_group aceita nomes prontos ("respiratory" no README) ou codigos CID-10.
grupos <- list(circulatorio = "cardiovascular", respiratorio = "respiratory")  # nomes do pacote [CONFERIR]
desfecho <- function(sistema, grupo) {
  # SIH (e CNES/SIA) exige o argumento month; SIM nao usa.
  imp <- if (grepl("^SIH", sistema)) sus_data_import(uf = UF, year = ANOS, month = 1:12, system = sistema)
         else sus_data_import(uf = UF, year = ANOS, system = sistema)
  imp |>
    sus_data_clean_encoding(lang = "pt") |> sus_data_standardize(lang = "pt") |>
    sus_data_filter_cid(disease_group = grupo, lang = "pt") |>
    sus_data_create_variables(create_age_groups = TRUE, create_calendar_vars = TRUE, lang = "pt") |>
    sus_data_aggregate(time_unit = "day", lang = "pt") |>          # [CONFERIR] time_unit x by/unit
    so_niteroi()
}
# O pacote importa pela UF inteira: filtra Niteroi (codigo de 6 digitos) depois da agregacao.
so_niteroi <- function(df) {
  col <- grep("munic.*resid", names(df), value = TRUE)[1]
  if (is.na(col)) stop("coluna de municipio de residencia nao encontrada: ", paste(names(df), collapse = ", "))
  df |> filter(substr(as.character(.data[[col]]), 1, 6) == COD6)
}
res <- list()
for (g in names(grupos)) for (s in c("SIM-DO", "SIH-RD")) {
  passo(s, " / ", g)
  r <- tryCatch(desfecho(s, grupos[[g]]), error = function(e) { passo("  falhou: ", conditionMessage(e)); NULL })
  if (!is.null(r)) { res[[paste(s, g)]] <- r
    sus_data_export(r, file_path = file.path(PASTA, paste0("climasus_", tolower(s), "_", g, ".csv")),
                    format = "csv", include_metadata = TRUE, overwrite = TRUE, lang = "pt") }
}

# 2) Ondas de calor (INMET) ------------------------------------------------------------
# Metodos do pacote: WHO, WMO, ECCA e local. O retorno e uma lista com $events, $daily e $summary.
# [CONFERIR] codigo da estacao INMET de Niteroi/RJ (ex.: A627 Niteroi? verifique com o inventario do INMET).
EST <- "A627"
# Argumentos conferidos com args(): years, uf, station_code, lang
clima_raw <- sus_climate_inmet(years = ANOS, uf = UF, station_code = EST, lang = "pt")
print(names(clima_raw))   # confira o nome da coluna de temperatura
# sus_climate_fill_inmet exige target_var (sem padrao): usa a 1a coluna com "temp" ou "tair" no nome. [CONFERIR]
alvo <- grep("temp|tair", names(clima_raw), value = TRUE, ignore.case = TRUE)[1]
passo("target_var = ", alvo)
clima <- sus_climate_fill_inmet(clima_raw, target_var = alvo)
for (m in c("WHO", "WMO", "ECCA")) {
  hw <- tryCatch(sus_climate_compute_heatwaves(clima, method = m, lang = "pt"), error = function(e) { passo(m, ": ", conditionMessage(e)); NULL })
  if (!is.null(hw)) {
    write_csv(hw$events,  file.path(PASTA, paste0("climasus_ondas_calor_eventos_", tolower(m), ".csv")))
    write_csv(hw$summary, file.path(PASTA, paste0("climasus_ondas_calor_resumo_", tolower(m), ".csv")))
  }
}

# 3) Exposicao-resposta (DLNM): obitos circulatorios x temperatura, defasagem de 0 a 7 dias -
# sus_mod_dlnm exige dados de saude agregados + clima unidos (sus_climate_aggregate) [CONFERIR estagio].
if (!is.null(res[["SIM-DO circulatorio"]])) {
  base <- sus_climate_aggregate(health_data = res[["SIM-DO circulatorio"]], climate_data = clima,
                                climate_var = "tair_dry_bulb_c", temporal_strategy = "distributed_lag", lag_days = 7)
  mod <- tryCatch(sus_mod_dlnm(base, outcome_col = "n_obitos", climate_col = "tair_dry_bulb_c", lag_max = 7,
                               family = "quasipoisson", alpha = 0.05, lang = "pt"), error = function(e) { passo("DLNM: ", conditionMessage(e)); NULL })
  if (!is.null(mod)) saveRDS(mod, file.path(PASTA, "climasus_dlnm_circulatorio.rds"))
}
passo("Concluido. Envie-me as mensagens de erro, se houver, para ajustar os argumentos marcados [CONFERIR].")
