# calor_niteroi

Calor extremo e saúde em Niterói (painel e scripts de coleta com dados abertos).

- `app.R` + `www/`: painel Shiny (bslib, echarts4r). Lê os arquivos de `dados/`.
- `coletar_dados_calor.R`: coleta dados públicos (Open-Meteo, INMET, SIM/SIH via DATASUS, InfoDengue) e gera `dados/`. A cidade é configurada no topo do script.
- `gerar_bairros_censo.R`: gera `dados/bairros_vulnerabilidade.csv` a partir do Censo 2022 (IBGE).

Para rodar localmente: abra a pasta no RStudio e use `shiny::runApp()`.

Para publicar (Posit Connect Cloud): na raiz do projeto rode `rsconnect::writeManifest()`, faça commit do `manifest.json` e publique a partir deste repositório com `app.R` como arquivo principal.

Os microdados (`*.rds`), o INMET bruto e a série horária não são versionados; rode o script de coleta para gerá-los.

## Referências relacionadas

- [climaSUS](https://climasus.github.io/): plataforma aberta de clima, ambiente e saúde pública para o SUS (pacote [climasus4r](https://bymaxanjos.github.io/climasus4r/), banco climasusDB e sistemas de alerta). Previsto para uso nos scripts de coleta e modelagem em uma próxima versão; os resultados seriam gravados em `dados/` e lidos pelo painel.

## Scripts auxiliares

- `gerar_bairros_censo.R`: indicadores por bairro do Censo 2022 (idosos de 60 anos ou mais e total de moradores).
- `gerar_geojson_bairros_rj_ibge.R`: baixa a malha de bairros do IBGE (Censo 2022) e grava `dados/bairros_niteroi.geojson`, usado no mapa.
- `gerar_desfechos_cid.R` e `cid_calor.R`: óbitos e internações por grupo de CID-10 (calor direto, circulatório, respiratório, renal e desidratação, geniturinário, gastroenterites). Os grupos são uma proposta técnica a validar com a vigilância.
- `climasus_pipeline.R`: etapa offline com o pacote climasus4r (ondas de calor e modelo de defasagem distribuída). Ainda não testada de ponta a ponta.

O índice de prioridade por bairro só é exibido quando há pelo menos duas colunas preenchidas em `dados/bairros_vulnerabilidade.csv`.
- `gerar_bairros_sexo_gestantes.R`: acrescenta "Mulheres (%)" (Censo 2022) e "Gestantes (n)" (e-SUS PEC ou SINASC, arquivo `dados/bairros_gestantes.csv`) aos indicadores de vulnerabilidade. Não entram no índice de prioridade.
- Desfechos por sexo e por gestantes e puérperas (SIM e SIH) são gerados por `gerar_desfechos_cid.R` depois de nova coleta com `coletar_dados_calor.R`.
- `gerar_bairros_renda.R`: mediana do rendimento do responsável por bairro (Censo 2022, IBGE, pasta de rendimento do responsável).
- `gerar_bairros_arborizacao.R`: moradores em vias arborizadas (%) por bairro (Pesquisa Urbanística do Entorno dos Domicílios, IBGE). É um indicador próximo, que não substitui a cobertura arbórea.
- Cobertura arbórea, refúgios e gestantes por bairro ainda dependem de dados da Prefeitura, do Plano ou do e-SUS PEC.
- A data da versão exibida no cabeçalho do painel fica em `VERSAO_DATA` no `app.R`.
