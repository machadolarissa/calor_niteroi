# Grupos de CID-10 propostos para desfechos ligados ao calor (validar com CODAV/Observatório)
grupos_cid <- list(
  calor_direto   = c("X30","T67"),
  circulatorio   = sprintf("I%02d", 0:99),
  respiratorio   = sprintf("J%02d", 0:99),
  renal_desidr   = c("N17","N18","N19","E86","E87"),
  geniturinario  = sprintf("N%02d", 0:39),
  gastroenterite = sprintf("A%02d", 0:9)
)
classifica_cid <- function(cid, grupo) substr(toupper(cid), 1, 3) %in% grupos_cid[[grupo]]
# Uso em coletar_dados_calor.R:
#  sim$g_circ <- classifica_cid(sim$CAUSABAS, "circulatorio")   # SIM
#  sih$g_resp <- classifica_cid(sih$DIAG_PRINC, "respiratorio") # SIH
# depois agregar por DTOBITO / DT_INTER e juntar à base diária
