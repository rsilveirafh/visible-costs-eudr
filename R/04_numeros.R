# -----------------------------------------------------------------------------
# 04_numeros.R
# Os números que vão para o texto da carta e a figura suplementar.
#
# Compara a média anual de 2019–2022 (antes da EUDR e da volta do PPCDAm) com
# a de 2023 em diante, no PRODES e no MapBiomas Alerta (RAD2025). Uso média
# anual e não a soma, porque os dois períodos têm tamanhos diferentes.
#
# O que entra: as saídas de 01 a 03 e dados-manuais/rad2025_matopiba_amacro.csv
# Saídas:
#   - data/numeros_chave.csv
#   - figuras/figura_s1.png
# -----------------------------------------------------------------------------


# 0. Setup ----

library(dplyr)     # manipulação de dados
library(ggplot2)   # gráficos
library(here)      # caminhos a partir da raiz do projeto
library(patchwork) # juntar os painéis da figura
library(readr)     # leitura e escrita de .csv
library(tidyr)     # pivotar tabelas

anual <- read_csv(here("data/desmatamento_anual.csv"), show_col_types = FALSE)
rad <- read_csv(here("dados-manuais/rad2025_matopiba_amacro.csv"), show_col_types = FALSE)
prioritarios <- read_csv(here("data/prioritarios_por_ano.csv"), show_col_types = FALSE)

# função acessória: variação (%) da média anual entre dois períodos
variacao <- function(ano, valor, antes, depois) {
	100 * (mean(valor[ano %in% depois]) / mean(valor[ano %in% antes]) - 1)
}


# 1. PRODES ----

# Dois recortes para o "depois": até 2025 (tudo consolidado) e até 2026
# (a taxa da Amazônia de 2026 ainda é estimativa do INPE)
prodes <- anual |>
	select(ano, Amazônia = amazonia_taxa_km2, Cerrado = cerrado_km2,
		   MATOPIBA = matopiba_km2, `Cerrado fora do MATOPIBA` = cerrado_fora_matopiba_km2,
		   AMACRO = amacro_km2) |>
	pivot_longer(-ano, names_to = "regiao", values_to = "km2")

numeros_prodes <- prodes |>
	group_by(regiao) |>
	summarise(
		media_2019_2022 = mean(km2[ano %in% 2019:2022]),
		media_2023_2025 = mean(km2[ano %in% 2023:2025]),
		media_2023_2026 = mean(km2[ano %in% 2023:2026]),
		var_ate_2025_pct = variacao(ano, km2, 2019:2022, 2023:2025),
		var_ate_2026_pct = variacao(ano, km2, 2019:2022, 2023:2026)
	) |>
	mutate(fonte = "PRODES (km²)")


# 2. MapBiomas Alerta (RAD2025) ----

numeros_rad <- rad |>
	group_by(regiao) |>
	summarise(
		media_2019_2022 = mean(area_ha[ano %in% 2019:2022]),
		media_2023_2025 = mean(area_ha[ano %in% 2023:2025]),
		var_ate_2025_pct = variacao(ano, area_ha, 2019:2022, 2023:2025)
	) |>
	mutate(fonte = "MapBiomas Alerta (ha)")

numeros <- bind_rows(numeros_prodes, numeros_rad) |>
	mutate(across(where(is.numeric), \(x) round(x, 1)))

write_csv(numeros, here("data/numeros_chave.csv"))
print(numeros, width = Inf)


# 3. Figura suplementar ----

# Cores: as três primeiras da paleta padrão, que já passaram no teste de
# daltonismo. Cada região tem sempre a mesma cor nos dois painéis.
cores <- c("Amazônia" = "#257de0", "Cerrado" = "#f47230", "MATOPIBA" = "#00b894")

# nomes em inglês para a figura, e um empurrão vertical nos rótulos do fim das
# linhas para MATOPIBA e Amazônia não se encostarem em 2026
rotulos <- c("Amazônia" = "Amazon", "Cerrado" = "Cerrado", "MATOPIBA" = "MATOPIBA")
empurra <- c("Amazônia" = -350, "Cerrado" = 0, "MATOPIBA" = 350)

tema <- theme_minimal(base_size = 11) +
	theme(
		panel.grid.minor = element_blank(),
		panel.grid.major.x = element_blank(),
		legend.position = "none",
		plot.title = element_text(face = "bold", size = 11),
		axis.title = element_text(colour = "#666666", size = 9)
	)

# 3.1. Painel A: desmatamento anual, com a linha em 2023
serie <- prodes |>
	filter(regiao %in% names(cores))

painel_a <- ggplot(serie, aes(ano, km2, colour = regiao)) +
	geom_vline(xintercept = 2022.5, linetype = "dashed", colour = "#999999", linewidth = 0.4) +
	geom_line(linewidth = 0.8) +
	geom_point(size = 1.6) +
	# o ponto de 2026 da Amazônia é estimativa: marcado vazado
	geom_point(data = filter(serie, regiao == "Amazônia", ano == 2026),
			   shape = 21, fill = "white", size = 2.2, stroke = 0.9) +
	geom_text(data = filter(serie, ano == max(ano)),
			  aes(y = km2 + empurra[regiao], label = rotulos[regiao]),
			  hjust = -0.15, size = 3.2, colour = "#191919") +
	annotate("text", x = 2022.6, y = 13500, label = "EUDR adopted;\nPPCDAm resumed",
			 hjust = 0, size = 2.8, colour = "#666666") +
	scale_colour_manual(values = cores) +
	scale_x_continuous(breaks = seq(2013, 2026, 2), expand = expansion(mult = c(0.02, 0.18))) +
	scale_y_continuous(labels = scales::label_comma(big.mark = ","), limits = c(0, NA)) +
	labs(title = "A. Annual clearing of native vegetation (PRODES)",
		 x = NULL, y = "km² per year") +
	tema

# 3.2. Painel B: quantos municípios cada bioma tinha na lista de prioritários
lista <- prioritarios |>
	mutate(regiao = if_else(biome == "Amazônia", "Amazônia", "Cerrado"))

painel_b <- ggplot(lista, aes(year, n_municipios, colour = regiao)) +
	geom_step(linewidth = 0.8) +
	geom_text(data = filter(lista, year == max(year)),
			  aes(label = rotulos[regiao]), hjust = -0.15, size = 3.2, colour = "#191919") +
	scale_colour_manual(values = cores) +
	scale_x_continuous(breaks = seq(2008, 2026, 3), expand = expansion(mult = c(0.02, 0.18))) +
	labs(title = "B. Municipalities on the federal priority list",
		 x = NULL, y = "municipalities") +
	tema

figura <- painel_a / painel_b + plot_layout(heights = c(1.6, 1)) +
	plot_annotation(caption = "Amazon: official PRODES rate (2026 = INPE estimate, open circle). Cerrado: PRODES Cerrado.\nMATOPIBA: 337 municipalities (IBGE/Embrapa), Cerrado plus forest clearing.\nPriority lists: MMA ordinances compiled by Seixas (2026).",
					theme = theme(plot.caption = element_text(size = 7.5, colour = "#666666", hjust = 0)))

ggsave(here("figuras/figura_s1.png"), figura, width = 18, height = 16, units = "cm", dpi = 300, bg = "white")
