# -----------------------------------------------------------------------------
# 02_soja.R
# Área plantada de soja por município (IBGE, Produção Agrícola Municipal).
#
# Serve para ver se o desmatamento no MATOPIBA anda junto com a expansão da
# soja, e quanto da soja do país está no MATOPIBA.
#
# O que entra:
#   - SIDRA, tabela 1612, variável 109 (área plantada, ha), produto 2713 (soja)
#   - data/desmatamento_municipal.csv (01_desmatamento.R), para a lista do MATOPIBA
#
# Saída:
#   - data/soja_municipios.csv (município × ano)
#   - data/soja_anual.csv      (Brasil e MATOPIBA por ano)
# -----------------------------------------------------------------------------


# 0. Setup ----

library(dplyr)    # manipulação de dados
library(here)     # caminhos a partir da raiz do projeto
library(httr2)    # downloads
library(jsonlite) # leitura de JSON
library(purrr)    # repetir uma função para vários itens (map)
library(readr)    # leitura e escrita de .csv

anos <- 2015:2025 # a PAM de 2025 é a última publicada (set/2026)


# 1. Download, um ano por vez ----

# A API do SIDRA limita o tamanho da resposta; um ano com todos os municípios
# do país cabe numa consulta só.
baixa_pam <- function(ano) {
	destino <- here(paste0("data-raw/sidra_1612_soja_", ano, ".json"))
	if (!file.exists(destino)) {
		paste0("https://apisidra.ibge.gov.br/values/t/1612/n6/all/v/109/p/", ano, "/c81/2713") |>
			request() |>
			req_retry(max_tries = 3) |>
			req_perform(path = destino)
	}
	# a primeira linha da resposta é o cabeçalho; valores sem dado vêm como "-" ou "..."
	fromJSON(destino)[-1, ] |>
		as_tibble() |>
		transmute(
			cod_ibge = D1C,
			ano = as.integer(D3N),
			soja_ha = suppressWarnings(as.numeric(V))
		)
}

soja <- map(anos, baixa_pam) |>
	list_rbind() |>
	mutate(soja_ha = coalesce(soja_ha, 0))


# 2. Recorte do MATOPIBA ----

matopiba <- read_csv(here("data/desmatamento_municipal.csv"), show_col_types = FALSE,
					 col_types = cols(cod_ibge = "c")) |>
	filter(matopiba) |>
	distinct(cod_ibge)

soja <- soja |>
	mutate(matopiba = cod_ibge %in% matopiba$cod_ibge)

write_csv(soja, here("data/soja_municipios.csv"))

soja |>
	group_by(ano) |>
	summarise(
		brasil_ha = sum(soja_ha),
		matopiba_ha = sum(soja_ha[matopiba]),
		pct_matopiba = 100 * matopiba_ha / brasil_ha
	) |>
	write_csv(here("data/soja_anual.csv"))
