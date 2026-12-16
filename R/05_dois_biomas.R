# -----------------------------------------------------------------------------
# 05_dois_biomas.R
# Teste de deslocamento dentro do município: nos municípios que têm floresta
# amazônica e cerrado, o desmatamento passou da floresta para o cerrado depois
# de 2023?
#
# Se a regra europeia (que só protege floresta) ou a fiscalização na Amazônia
# empurrassem a abertura de área para a savana, o lugar mais fácil de ver isso
# seria o próprio município, onde o mesmo produtor pode escolher o que abrir.
#
# O que entra: data/desmatamento_municipal.csv (01_desmatamento.R)
# Saídas:
#   - data/dois_biomas_anual.csv     (parte do cerrado no total, por ano)
#   - data/dois_biomas_municipio.csv (parte do cerrado antes e depois, por município)
# -----------------------------------------------------------------------------


# 0. Setup ----

library(dplyr)    # manipulação de dados
library(here)     # caminhos a partir da raiz do projeto
library(readr)    # leitura e escrita de .csv
library(tidyr)    # pivotar tabelas

municipal <- read_csv(here("data/desmatamento_municipal.csv"), show_col_types = FALSE,
					  col_types = cols(cod_ibge = "c"))


# 1. Municípios com os dois biomas ----

# Fico com os municípios que aparecem nos dois PRODES em algum ano, de 2013
# (início da série anual do Cerrado) em diante. Ano sem registro vira 0 km².
dois <- municipal |>
	filter(ano >= 2013) |>
	select(cod_ibge, uf, matopiba, ano, bioma, desmat_km2) |>
	pivot_wider(names_from = bioma, values_from = desmat_km2, values_fill = 0) |>
	rename(floresta = Amazônia, cerrado = Cerrado)

com_os_dois <- municipal |>
	distinct(cod_ibge, bioma) |>
	count(cod_ibge) |>
	filter(n == 2)

dois <- dois |>
	semi_join(com_os_dois, by = join_by(cod_ibge)) |>
	complete(nesting(cod_ibge, uf, matopiba), ano, fill = list(floresta = 0, cerrado = 0))

cat("municípios com os dois biomas:", n_distinct(dois$cod_ibge), "\n")


# 2. Parte do cerrado no desmatamento total, por ano ----

anual <- dois |>
	group_by(ano) |>
	summarise(
		floresta_km2 = sum(floresta),
		cerrado_km2 = sum(cerrado),
		pct_cerrado = 100 * cerrado_km2 / (floresta_km2 + cerrado_km2)
	)

write_csv(anual, here("data/dois_biomas_anual.csv"))
print(anual |> mutate(across(where(is.numeric), \(x) round(x, 1))), n = Inf)


# 3. Antes e depois, município a município ----

# Para cada município, a parte do cerrado em 2019–2022 e em 2023–2026.
# Só entram os que desmataram pelo menos 1 km² em cada período, para a
# proporção não pular de 0 a 100% por causa de um polígono.
por_municipio <- dois |>
	filter(ano >= 2019) |>
	mutate(periodo = if_else(ano <= 2022, "antes", "depois")) |>
	group_by(cod_ibge, uf, matopiba, periodo) |>
	summarise(total = sum(floresta + cerrado), cerrado = sum(cerrado), .groups = "drop") |>
	filter(total >= 1) |>
	mutate(pct_cerrado = 100 * cerrado / total) |>
	select(-cerrado) |>
	pivot_wider(names_from = periodo, values_from = c(total, pct_cerrado)) |>
	filter(!is.na(pct_cerrado_antes), !is.na(pct_cerrado_depois)) |>
	mutate(diferenca = pct_cerrado_depois - pct_cerrado_antes)

write_csv(por_municipio, here("data/dois_biomas_municipio.csv"))

# Teste pareado de Wilcoxon: a parte do cerrado mudou entre os períodos?
teste <- wilcox.test(por_municipio$pct_cerrado_depois, por_municipio$pct_cerrado_antes,
					 paired = TRUE, conf.int = TRUE)

cat("\nmunicípios no teste:", nrow(por_municipio),
	"\nmediana da diferença (pontos percentuais):", round(median(por_municipio$diferenca), 2),
	"\nestimativa de Hodges-Lehmann:", round(teste$estimate, 2),
	" IC95%:", round(teste$conf.int, 2),
	" p =", signif(teste$p.value, 2), "\n")

# o mesmo, só no MATOPIBA
so_matopiba <- filter(por_municipio, matopiba)
teste_mtp <- wilcox.test(so_matopiba$pct_cerrado_depois, so_matopiba$pct_cerrado_antes,
						 paired = TRUE, conf.int = TRUE)
cat("MATOPIBA:", nrow(so_matopiba), "municípios; estimativa:", round(teste_mtp$estimate, 2),
	" IC95%:", round(teste_mtp$conf.int, 2), " p =", signif(teste_mtp$p.value, 2), "\n")
