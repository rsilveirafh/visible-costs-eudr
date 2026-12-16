# -----------------------------------------------------------------------------
# 01_desmatamento.R
# Desmatamento anual na Amazônia, no Cerrado e no MATOPIBA, pelo PRODES/INPE.
#
# O que entra:
#   - taxa oficial do PRODES Amazônia Legal (km² por ano, por estado);
#   - desmatamento do PRODES Cerrado e do PRODES Amazônia por município;
#   - lista oficial dos 337 municípios do MATOPIBA (IBGE, 2021);
#   - lista dos 32 municípios da AMACRO (dados-manuais/, lançamento de 2021);
#   - lista de municípios prioritários do MMA (Seixas 2026, Zenodo).
#
# Saídas:
#   - data/desmatamento_anual.csv     (uma linha por ano)
#   - data/desmatamento_municipal.csv (município × ano × bioma)
#   - data/prioritarios_por_ano.csv   (tamanho da lista de cada bioma por ano)
# -----------------------------------------------------------------------------


# 0. Setup ----

library(dplyr)    # manipulação de dados
library(here)     # caminhos a partir da raiz do projeto
library(httr2)    # downloads
library(jsonlite) # leitura de JSON
library(purrr)    # repetir uma função para vários itens (map)
library(readr)    # leitura e escrita de .csv
library(readxl)   # leitura da planilha do IBGE
library(tidyr)    # completar e pivotar tabelas

dir.create(here("data-raw"), showWarnings = FALSE)
dir.create(here("data"), showWarnings = FALSE)

# função acessória: baixa um arquivo só se ele ainda não estiver no computador
baixa <- function(url, destino) {
	if (!file.exists(destino)) {
		request(url) |>
			req_retry(max_tries = 3) |>
			req_perform(path = destino)
	}
	destino
}

# endereço dos arquivos do painel do PRODES no TerraBrasilis
prodes_url <- "https://terrabrasilis.dpi.inpe.br/app/prodes/dashboard/deforestation/files"

# função acessória: lê um arquivo de dados do painel e devolve uma tabela com
# uma linha por área (loi = camada, loiname = número interno da área) e período.
# Cada período vai de 1º de agosto a 31 de julho; uso como "ano" o do fim.
le_prodes <- function(arquivo) {
	fromJSON(arquivo, simplifyVector = FALSE)$periods |>
		map(\(periodo) {
			periodo$features |>
				map(\(f) tibble(
					loi = f$loi,
					gid = f$loiname,
					area_km2 = sum(map_dbl(f$areas, "area"))
				)) |>
				list_rbind() |>
				mutate(
					inicio = periodo$startDate$year,
					ano = periodo$endDate$year
				)
		}) |>
		list_rbind()
}

# função acessória: liga o número interno do painel ao código IBGE do município
le_nomes_municipios <- function(arquivo) {
	camadas <- fromJSON(arquivo, simplifyVector = FALSE)$lois
	mun <- camadas |> keep(\(camada) camada$name == "mun") |> pluck(1)
	list(
		loi = mun$gid,
		nomes = mun$loinames |>
			map(\(m) tibble(gid = m$gid, municipio = m$loiname, cod_ibge = as.character(m$codibge))) |>
			list_rbind()
	)
}


# 1. Taxa oficial da Amazônia Legal ----

# A taxa oficial corrige as áreas cobertas por nuvem e é o número que o INPE
# divulga. Fica num arquivo próprio, cujo nome muda a cada ano (rates2026.json
# traz a série até 2026; o valor de 2026 ainda é estimativa, e o consolidado
# sai no primeiro semestre de 2027).
taxa_amazonia <- le_prodes(baixa(
	paste0(prodes_url, "/rates2026.json"),
	here("data-raw/prodes_amazonia_taxas.json")
)) |>
	group_by(ano) |>
	summarise(amazonia_taxa_km2 = sum(area_km2))


# 2. Desmatamento por município ----

# 2.1. Cerrado: o PRODES Cerrado mapeia todo o bioma, então a soma dos
# municípios é a própria taxa do bioma (2026: 5.516,69 km², número oficial)

nomes_cerrado <- le_nomes_municipios(baixa(
	paste0(prodes_url, "/config/loinames/prodes_cerrado.json"),
	here("data-raw/prodes_cerrado_nomes.json")
))

cerrado_mun <- le_prodes(baixa(
	paste0(prodes_url, "/data/prodes_cerrado.json"),
	here("data-raw/prodes_cerrado_dados.json")
)) |>
	filter(loi == nomes_cerrado$loi, inicio != 1500) |>
	inner_join(nomes_cerrado$nomes, by = join_by(gid)) |>
	transmute(cod_ibge, municipio, ano, bioma = "Cerrado", desmat_km2 = area_km2)

# 2.2. Amazônia: incremento mapeado por município (sem a correção de nuvens;
# por isso a soma não bate com a taxa oficial e só serve para recortes)

nomes_amazonia <- le_nomes_municipios(baixa(
	paste0(prodes_url, "/config/loinames/prodes_legal_amazon.json"),
	here("data-raw/prodes_amazonia_nomes.json")
))

amazonia_mun <- le_prodes(baixa(
	paste0(prodes_url, "/data/prodes_legal_amazon.json"),
	here("data-raw/prodes_amazonia_dados.json")
)) |>
	filter(loi == nomes_amazonia$loi, inicio != 1500) |>
	inner_join(nomes_amazonia$nomes, by = join_by(gid)) |>
	transmute(cod_ibge, municipio, ano, bioma = "Amazônia", desmat_km2 = area_km2)


# 3. MATOPIBA ----

# Lista oficial do IBGE (Quadro Geográfico, 2021), a mesma delimitação da
# Embrapa (2015) usada pelo MapBiomas: 337 municípios (MA 135, TO 139, PI 33, BA 30)

matopiba <- read_excel(baixa(
	"https://geoftp.ibge.gov.br/organizacao_do_territorio/estrutura_territorial/MATOPIBA/2021/MATOPIBA_2021.xls",
	here("data-raw/matopiba_ibge_2021.xls")
)) |>
	transmute(cod_ibge = as.character(CD_MUN))

stopifnot(nrow(matopiba) == 337)


# 4. AMACRO ----

# Não há ato oficial com a lista (a zona ainda depende de decreto). Uso os 32
# municípios divulgados no lançamento, em 2021, que somam cerca de 465 mil km²
# na malha do IBGE, perto dos 454 mil km² que a Sudam informa.
# Ligo pelo nome, sem acento e sem pontuação, dentro de cada estado.

# função acessória: deixa o nome sem acento, sem pontuação e em minúsculas
normaliza <- function(x) {
	tolower(iconv(gsub("[^[:alnum:] ]", "", x), "UTF-8", "ASCII//TRANSLIT"))
}

amacro <- read_csv(here("dados-manuais/amacro_municipios.csv"), show_col_types = FALSE) |>
	mutate(chave = paste(c(AM = "13", AC = "12", RO = "11")[uf], normaliza(municipio))) |>
	inner_join(
		nomes_amazonia$nomes |>
			mutate(chave = paste(substr(cod_ibge, 1, 2), normaliza(municipio))) |>
			distinct(chave, cod_ibge),
		by = join_by(chave)
	)

stopifnot(nrow(amacro) == 32)

# junto os dois biomas numa tabela só e marco quem é do MATOPIBA e da AMACRO
municipal <- bind_rows(cerrado_mun, amazonia_mun) |>
	mutate(
		uf = substr(cod_ibge, 1, 2),
		matopiba = cod_ibge %in% matopiba$cod_ibge,
		amacro = cod_ibge %in% amacro$cod_ibge
	)

write_csv(municipal, here("data/desmatamento_municipal.csv"))


# 5. Série anual ----

# O PRODES Cerrado começa a ter dado municipal anual em 2013 (antes era bienal)
anual <- municipal |>
	group_by(ano) |>
	summarise(
		cerrado_km2 = sum(desmat_km2[bioma == "Cerrado"]),
		matopiba_cerrado_km2 = sum(desmat_km2[bioma == "Cerrado" & matopiba]),
		matopiba_floresta_km2 = sum(desmat_km2[bioma == "Amazônia" & matopiba]),
		# AMACRO: incremento mapeado do PRODES Amazônia, sem correção de nuvens
		amacro_km2 = sum(desmat_km2[amacro])
	) |>
	inner_join(taxa_amazonia, by = join_by(ano)) |>
	filter(ano >= 2013) |>
	mutate(
		matopiba_km2 = matopiba_cerrado_km2 + matopiba_floresta_km2,
		cerrado_fora_matopiba_km2 = cerrado_km2 - matopiba_cerrado_km2,
		# parte do Cerrado que cai no MATOPIBA e comparação com a Amazônia
		pct_cerrado_no_matopiba = 100 * matopiba_cerrado_km2 / cerrado_km2,
		cerrado_sobre_amazonia = cerrado_km2 / amazonia_taxa_km2,
		matopiba_sobre_amazonia = matopiba_km2 / amazonia_taxa_km2
	)

write_csv(anual, here("data/desmatamento_anual.csv"))


# 6. Municípios prioritários por bioma ----

# Compilação das portarias do MMA de 2008 a 2026 (Seixas 2026, Zenodo,
# doi:10.5281/zenodo.24092794, licença MIT). Mostra a diferença de atenção
# entre os biomas: quantos municípios cada lista tinha em cada ano.
prioritarios <- read_csv(
	baixa("https://zenodo.org/api/records/24092794/files/priority_list.csv/content",
		  here("data-raw/lista_prioritarios.csv")),
	show_col_types = FALSE
) |>
	filter(priority == 1) |>
	count(biome, year, name = "n_municipios") |>
	complete(biome, year, fill = list(n_municipios = 0))

write_csv(prioritarios, here("data/prioritarios_por_ano.csv"))
