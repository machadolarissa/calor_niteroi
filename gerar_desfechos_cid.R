# gerar_desfechos_cid.R -- gera os CSVs diarios por grupo de CID-10 a partir dos .rds ja baixados (sem baixar de novo)
# Entrada: dados/sim_niteroi.rds e dados/sih_niteroi.rds (criados por coletar_dados_calor.R)
# Saida:   dados/sim_obitos_cid_diarios_niteroi.csv e dados/sih_internacoes_cid_diarias_niteroi.csv
# Rodar a partir da pasta do projeto (a que contem dados/). Sem teste.
suppressPackageStartupMessages({ library(dplyr); library(readr); library(lubridate) })
PASTA <- if (dir.exists("dados")) "dados" else file.path("..", "dados")
SLUG <- "niteroi"

# Mesmos grupos de cid_calor.R (proposta tecnica; validar com a CODAV)
grupos_cid <- list(
  calor_direto = c("X30", "T67"), circulatorio = sprintf("I%02d", 0:99), respiratorio = sprintf("J%02d", 0:99),
  renal_desidratacao = c("N17", "N18", "N19", "E86", "E87"), geniturinario = sprintf("N%02d", 0:39),
  gastroenterite = sprintf("A%02d", 0:9))
por_grupo <- function(df, col) {
  bind_rows(lapply(names(grupos_cid), function(g)
    df |> filter(!is.na(data), substr(toupper(.data[[col]]), 1, 3) %in% grupos_cid[[g]]) |>
      count(data, name = "n") |> mutate(grupo = g))) |> select(data, grupo, n)
}

sim <- readRDS(file.path(PASTA, paste0("sim_", SLUG, ".rds")))
sih <- readRDS(file.path(PASTA, paste0("sih_", SLUG, ".rds")))
if (!"data" %in% names(sim)) sim <- sim |> mutate(data = as.Date(DTOBITO, format = "%d%m%Y"))
if (!"data" %in% names(sih)) sih <- sih |> mutate(data = ymd(DT_INTER))

so <- por_grupo(sim, "CAUSABAS"); si <- por_grupo(sih, "DIAG_PRINC")

# ---- Recortes por sexo e gestantes (entram como "grupos" extras: fem, masc, gestante) ----
# SEXO aceita codigo ou rotulo. SIM: 1 masc, 2 fem. SIH: 1 masc, 3 fem (as vezes 2).
# Gestantes: SIM = OBITOGRAV sim (obito na gravidez/parto/aborto) ou OBITOPUERP = 1 (puerperio ate 42 dias);
# SIH = diagnostico principal do capitulo XV (O00-O99), que e uma aproximacao: nao mede toda gestante internada por outra causa.
rec <- function(df, nome, cond) {
  if (is.null(cond)) { message("  (", nome, ": coluna ausente; rode coletar_dados_calor.R de novo)"); return(NULL) }
  df |> filter(!is.na(data), cond) |> count(data, name = "n") |> mutate(grupo = nome) |> select(data, grupo, n)
}
txt <- function(x) toupper(trimws(as.character(x)))
tem <- function(df, col) col %in% names(df)
so_ext <- bind_rows(
  rec(sim, "fem",  if (tem(sim, "SEXO")) txt(sim$SEXO) %in% c("2", "F", "FEMININO")),
  rec(sim, "masc", if (tem(sim, "SEXO")) txt(sim$SEXO) %in% c("1", "M", "MASCULINO")),
  rec(sim, "gestante", if (tem(sim, "OBITOGRAV") || tem(sim, "OBITOPUERP"))
        (if (tem(sim, "OBITOGRAV")) txt(sim$OBITOGRAV) %in% c("1", "SIM") else FALSE) |
        (if (tem(sim, "OBITOPUERP")) txt(sim$OBITOPUERP) %in% c("1") else FALSE)))
si_ext <- bind_rows(
  rec(sih, "fem",  if (tem(sih, "SEXO")) txt(sih$SEXO) %in% c("3", "2", "F", "FEMININO")),
  rec(sih, "masc", if (tem(sih, "SEXO")) txt(sih$SEXO) %in% c("1", "M", "MASCULINO")),
  rec(sih, "gestante", substr(toupper(sih$DIAG_PRINC), 1, 1) == "O"))
so <- bind_rows(so, so_ext); si <- bind_rows(si, si_ext)
write_csv(so, file.path(PASTA, paste0("sim_obitos_cid_diarios_", SLUG, ".csv")))
write_csv(si, file.path(PASTA, paste0("sih_internacoes_cid_diarias_", SLUG, ".csv")))
message("Obitos por grupo:"); print(count(so, grupo, wt = n, name = "total"))
message("Internacoes por grupo:"); print(count(si, grupo, wt = n, name = "total"))
message("Pronto. Feche e abra o painel (Run App).")
