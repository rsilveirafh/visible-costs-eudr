# -----------------------------------------------------------------------------
# 03_exportacoes.R
# Para onde vai a soja: exportações por estado de origem e destino (Comex Stat).
#
# Serve para pesar a União Europeia ao lado da China, o ponto levantado no
# texto: se quase toda a soja do MATOPIBA vai para a China, a EUDR tem pouco
# alcance sobre ela.
#
# O que entra:
#   - API do Comex Stat (MDIC), soja em grão (NCM 1201.90.00) e farelo
#     (2304.00.10 e 2304.00.90), em kg, de 2019 até o último mês publicado
#
# Saída:
#   - data/exportacoes_soja.csv (estado × ano × destino: China, UE, outros)
# -----------------------------------------------------------------------------


# 0. Setup ----

library(dplyr)    # manipulação de dados
library(here)     # caminhos a partir da raiz do projeto
library(httr2)    # consultas à API
library(jsonlite) # leitura de JSON
library(purrr)    # repetir uma função para vários itens (map)
library(readr)    # leitura e escrita de .csv
library(tidyr)    # pivotar tabelas

api <- "https://api-comexstat.mdic.gov.br/general"
ncm_soja <- c("12019000", "23040010", "23040090")

# Atenção: o Comex Stat tem códigos próprios de UF (a Bahia é 32, não 29).
# Os estados do MATOPIBA são MA (21), TO (17), PI (22) e BA (32).
uf_comex <- c(MA = "21", TO = "17", PI = "22", BA = "32", MT = "52", GO = "53", PR = "42", RS = "45")

# função acessória: faz uma consulta à API e devolve a tabela.
# Com monthDetail = FALSE, a API soma os meses de cada ano.
consulta <- function(filtros, detalhes, destino) {
	if (!file.exists(destino)) {
		request(api) |>
			req_url_query(language = "pt") |>
			req_body_json(list(
				flow = "export",
				monthDetail = FALSE,
				period = list(from = "2019-01", to = "2026-11"),
				filters = filtros,
				details = detalhes,
				metrics = list("metricKG")
			)) |>
			req_retry(max_tries = 5) |>  # a API devolve erro 429 quando cansa
			req_perform(path = destino)
	}
	fromJSON(destino)$data$list |>
		as_tibble() |>
		mutate(kg = as.numeric(metricKG), ano = as.integer(year))
}


# 1. Consultas ----

filtro_soja <- list(filter = "ncm", values = as.list(ncm_soja))
filtro_uf <- list(filter = "state", values = as.list(unname(uf_comex)))

# 1.1. Total e China, por estado e país
por_pais <- consulta(
	list(filtro_soja, filtro_uf),
	list("state", "country"),
	here("data-raw/comex_soja_uf_pais.json")
)

# 1.2. União Europeia (bloco 22), por estado
por_ue <- consulta(
	list(filtro_soja, filtro_uf, list(filter = "economicBlock", values = list("22"))),
	list("state"),
	here("data-raw/comex_soja_uf_ue.json")
)


# 2. Tabela final ----

exportacoes <- por_pais |>
	group_by(estado = state, ano) |>
	summarise(
		total_t = sum(kg) / 1000,
		china_t = sum(kg[country == "China"]) / 1000,
		.groups = "drop"
	) |>
	left_join(
		por_ue |> transmute(estado = state, ano, ue_t = kg / 1000),
		by = join_by(estado, ano)
	) |>
	mutate(
		ue_t = coalesce(ue_t, 0),
		matopiba = estado %in% c("Maranhão", "Tocantins", "Piauí", "Bahia"),
		pct_china = 100 * china_t / total_t,
		pct_ue = 100 * ue_t / total_t
	)

write_csv(exportacoes, here("data/exportacoes_soja.csv"))
