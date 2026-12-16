# Visible costs of European deforestation policy?

Dados e análises da carta que retoma "Hidden costs of Europe's deforestation policy" (Fernandes et al. 2023, *Science* 379: 341–342). A pergunta é se, depois de 2023, o desmatamento no Brasil se concentrou no Cerrado, sobretudo no MATOPIBA, que a lei europeia contra o desmatamento (EUDR) deixa de fora por proteger só floresta.

Tudo em R, com dados públicos, do download à figura.

## Roteiro

| Script | O que faz | Fonte |
|---|---|---|
| [`R/01_desmatamento.R`](R/01_desmatamento.R) | série anual da Amazônia (taxa oficial), do Cerrado e do MATOPIBA; municípios prioritários por bioma | PRODES/INPE, IBGE, Seixas (2026) |
| [`R/02_soja.R`](R/02_soja.R) | área plantada de soja por município | IBGE, PAM (SIDRA 1612) |
| [`R/03_exportacoes.R`](R/03_exportacoes.R) | exportação de soja por estado e destino (China, UE, outros) | Comex Stat/MDIC |
| [`R/04_numeros.R`](R/04_numeros.R) | médias por período, variações e a figura suplementar | saídas acima e RAD2025 |
| [`R/05_dois_biomas.R`](R/05_dois_biomas.R) | nos municípios com floresta e cerrado, o desmatamento passou de um para o outro? | PRODES |

As análises detalhadas, com gráficos, tabelas, cuidados e referências, estão na página do projeto: <https://rsilveirafh.github.io/visible-costs-eudr/>. Ela é gerada por [`index.qmd`](index.qmd) (Quarto) e fica em `docs/`.

![Figura suplementar](figuras/figura_s1.png)

## Fontes

| Dado | Fonte |
|---|---|
| Taxa anual de desmatamento da Amazônia Legal | PRODES/INPE, [TerraBrasilis](https://terrabrasilis.dpi.inpe.br/app/dashboard/deforestation/biomes/legal_amazon/rates) |
| Desmatamento anual por município (Cerrado e Amazônia) | PRODES/INPE, painel do TerraBrasilis |
| Municípios do MATOPIBA (337) | IBGE, [Quadro Geográfico](https://www.ibge.gov.br/geociencias/organizacao-do-territorio/estrutura-territorial/34329-matopiba.html), delimitação da Embrapa (2015) |
| Municípios da AMACRO (32) | lista do lançamento da zona (2021); não há ato oficial ([`dados-manuais/`](dados-manuais/)) |
| MATOPIBA e AMACRO pelo MapBiomas | MapBiomas Alerta, [RAD2025](https://alerta.mapbiomas.org/relatorio/), Tabelas 22 e 23 (digitadas em [`dados-manuais/`](dados-manuais/)) |
| Municípios prioritários | Seixas, H. T. (2026). *Lista de municípios prioritários no combate ao desmatamento na Amazônia e Cerrado*, v2.0.0. Zenodo. [doi:10.5281/zenodo.24092794](https://doi.org/10.5281/zenodo.24092794) |
| Área plantada de soja | IBGE, [SIDRA](https://sidra.ibge.gov.br/tabela/1612), tabela 1612 |
| Exportações de soja | MDIC, [Comex Stat](https://comexstat.mdic.gov.br) |

## Como rodar

Instale os pacotes listados em [`DESCRIPTION`](DESCRIPTION) e rode os scripts em ordem, a partir da raiz do projeto:

```r
source("R/01_desmatamento.R")
source("R/02_soja.R")
source("R/03_exportacoes.R")
source("R/04_numeros.R")
source("R/05_dois_biomas.R")
```

Os downloads ficam em `data-raw/` (fora do git), as tabelas em `data/` e a figura em `figuras/`.

Para gerar a página de novo, com o [Quarto](https://quarto.org) instalado:

```bash
quarto render
```

## Licença

Código sob MIT. Os dados seguem as licenças das fontes.
