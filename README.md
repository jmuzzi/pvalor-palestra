# O p-valor além do 0,05 · The p-value beyond 0.05

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.24942168.svg)](https://doi.org/10.5281/zenodo.24942168)

Código, simulações e slides da palestra **"O p-valor além do 0,05"**, apresentada por João Muzzi, Ph.D, em outubro de 2026 no Programa de Pós-Graduação em Parasitologia, Patologia e Microbiologia da Universidade Federal do Paraná (UFPR).

Code, simulations and slides of the talk **"The p-value beyond 0.05"** (in Portuguese, with an English version of the slides), given by João Muzzi, Ph.D, in October 2026 at the Graduate Program in Parasitology, Pathology and Microbiology of the Federal University of Paraná (UFPR), Brazil.

**Artigo completo · Full article:** [quantumds.tech/pt/palestras/p-valor](https://quantumds.tech/pt/palestras/p-valor/) · [quantumds.tech/en/talks/p-value](https://quantumds.tech/en/talks/p-value/)
**Apresentação interativa · Interactive presentation:** [apps.quantumds.tech/pvalue](https://apps.quantumds.tech/pvalue/)
**Autor · Author:** [jmuzzi.quantumds.tech](https://jmuzzi.quantumds.tech) · ORCID [0000-0002-6994-5577](https://orcid.org/0000-0002-6994-5577)

## Conteúdo · Contents

| Pasta · Folder | O que tem · What it holds |
|---|---|
| `app/` | Apresentação interativa em Shiny. `replicar.R` reúne o código de todas as simulações (poder estatístico, maldição do vencedor, comparações múltiplas e outras); o app executa cada bloco e mostra o código no slide. · Interactive Shiny presentation; `replicar.R` holds the code of every simulation. |
| `slides/` | Versões em R Markdown, em português e em inglês, com o HTML renderizado. · R Markdown versions (PT and EN) with rendered HTML. |
| `figures/` | Scripts Python das figuras estáticas, incluindo as 29 equipes de Silberzahn et al. (2018). · Python scripts for the static figures. |
| `deploy/` | Dockerfile e docker-compose usados para servir o app. · Container files used to serve the app. |

## Como rodar · How to run

```r
install.packages(c("shiny", "bslib", "ggplot2", "patchwork", "plotly", "pwr", "systemfonts", "ragg", "scales"))
shiny::runApp("app")
```

Na primeira execução, as simulações rodam e o resultado é guardado em `app/cache/` (alguns minutos). Navegação: ← → · `+`/`−` fonte · `T` menu · `N` notas · `F` tela cheia.
The first run executes the simulations and caches them in `app/cache/` (a few minutes).

Figuras · Figures: `python3 figures/figura_29_equipes.py pt` (ou `en`) e `python3 figures/make_figures.py` (matplotlib).

## Fontes de dados · Data sources

- 29 equipes: Silberzahn R et al. (2018). Many analysts, one data set. *Advances in Methods and Practices in Psychological Science* 1(3):337–356. [doi:10.1177/2515245917747646](https://doi.org/10.1177/2515245917747646). Razões de chances e IC 95% transcritos da Figura 2 e conferidos com a tabela pública do projeto no OSF ([osf.io/c9mkx](https://osf.io/c9mkx)). Formato da figura adaptado de FiveThirtyEight (2015), "Science Isn't Broken".
- Correlação espúria: Vigen T., *Spurious Correlations*, tylervigen.com (CC BY 4.0).
- As demais referências estão no slide "Referências" do app. · Other references are listed in the app's reference slide.

Três imagens de terceiros mostradas na palestra (um meme, a figura do salmão de Bennett et al. e uma foto de DataInterview.com) **não** estão neste repositório; o app mostra um aviso no lugar delas.
Three third-party images shown in the talk are **not** included; the app shows a placeholder instead.

## Licença · License

- Código (`*.R`, `*.py`, `*.js`, `*.css`, `deploy/`): MIT, ver `LICENSE`.
- Slides, textos e figuras próprias: [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/).
- Fontes Inter e Montserrat: SIL Open Font License 1.1 (`app/www/fonts/OFL-*.txt`).
- Logotipos da Quantum Data Science (`app/www/img/*-cor.svg`): não licenciados para reuso. · Not licensed for reuse.

## Como citar · How to cite

Muzzi JCD (2026). *O p-valor além do 0,05 (The p-value beyond 0.05): código, simulações e slides*. Zenodo. [doi:10.5281/zenodo.24942168](https://doi.org/10.5281/zenodo.24942168)

Este DOI aponta sempre para a versão mais recente; cada versão tem também o seu próprio DOI (v1.0.0: 10.5281/zenodo.24942169). Ver também `CITATION.cff`. · This DOI always resolves to the latest version.
