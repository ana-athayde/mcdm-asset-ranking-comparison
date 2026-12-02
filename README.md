# mcdm-asset-ranking-comparison

R scripts comparing seven multi-criteria decision-making (MCDM) methods for ranking critical network assets against an expert consensus ranking.

These scripts accompany the undergraduate thesis:

> Athayde, A. P. C. *Comparação de métodos de decisão multicritério para o ranqueamento de ativos críticos na priorização de correções de segurança*. Trabalho de Conclusão de Curso (Bacharelado em Ciência da Computação), Universidade do Estado de Santa Catarina (UDESC), 2026. Advisor: Rafael R. Obelheiro.

## What the script does

`mcdm_comparison.R` runs the full evaluation described in Chapters 3 and 4 of the thesis:

1. Builds the decision matrix: 50 assets × 7 behavioral metrics (m1–m7) computed from network flows over a three-day window.
2. Builds the expert consensus ranking: sum of the positions given by experts E02–E07 (E01 is excluded), ties broken alphabetically.
3. Applies seven MCDM methods with equal weights (1/7) and all criteria as benefit criteria:

   | Method | Normalization | Parameters |
   |---|---|---|
   | TOPSIS | Vector | Euclidean distance to the ideal and anti-ideal solutions |
   | SAW | Max–min | Weighted sum |
   | AHP | Sum (principal eigenvector) | Pairwise comparisons derived from value ratios; equally important criteria |
   | VIKOR | Max–min | v = 0.5 |
   | PROMETHEE II | — | Type I (usual) preference function |
   | ELECTRE III | — | q = 0, p = 10⁻⁶, no veto |
   | FUCA | — | Weighted sum of positions |

4. Compares each method ranking with the consensus: Spearman correlation and hits among the top 10 and top 25 assets.
5. Measures agreement among the experts and among the methods (Kendall's W) and compares each expert with the consensus of the other five.
6. Ranks the assets by each metric alone (baseline) and lists the assets with the largest errors.
7. Aggregates the method rankings (rank sum, Borda count, median, Copeland, Kemeny–Young, Markov chains).
8. Runs two sensitivity analyses: an alternative computation of metric m3 (daily maximum) and the consensus without expert E02.

## Requirements

- R ≥ 4.6 (tested with R 4.6.1)
- Packages:
  - [`mcdabench`](https://CRAN.R-project.org/package=mcdabench) 1.1.2
  - [`DescTools`](https://CRAN.R-project.org/package=DescTools) [version]

```r
install.packages(c("mcdabench", "DescTools"))
```

## Data

**The input data are not included in this repository.**

- **Network flows:** the metrics were computed from the *Unified Host and Network Data Set* of the Los Alamos National Laboratory (LANL), days 8–10. The data set is public, but access requires accepting LANL's terms of use: [insert LANL URL].
- **Metrics and expert rankings:** produced in the master's research of J. B. Silva (in progress) and not distributed here.

The script expects the following files in a folder named `dados_topsis_avaliacao_2026-11-04/`, next to the script:

| File | Columns used |
|---|---|
| `avaliacoes_especialistas.csv` | `Especialista`, `Dispositivo`, `Posicao` |
| `metricas_topsis_brutas_199.csv` | `Dia`, `Dispositivo`, `m1`–`m8` (daily metrics) |
| `ativos_amostra_199.csv` | `Dispositivo`, `Hosts_internos`, `Portas_importantes`, `Fluxos_portas_importantes`, `Trafego_portas_importantes_bytes` (three-day totals) |

## How to run

Open R in the repository folder (with the data folder inside it) and run:

```r
source("mcdm_comparison.R")
```

Options (set before `source()`):

- `SO_FUNCOES <- TRUE`: loads the functions only, without running the analysis.
- `SEM_E02 <- TRUE`: reruns the whole analysis without expert E02 (output folders get the suffix `_sem_E02`). The sensitivity analysis without E02 already runs automatically.

## Output

The script prints the results to the console and saves them in:

- `resultados_7metricas_m3_plataforma/`: main results (m3 from the evaluation platform)
- `resultados_7metricas_m3_maximo/`: results with m3 as the daily maximum (sensitivity analysis)
- `especialistas_vs_consenso.csv`: each expert compared with the consensus of the others

Each results folder contains the method rankings, the comparisons with the consensus, the aggregated rankings, top-k hits, the baseline by metric, the largest errors, the decision matrix and the rank heatmap (`heatmap_rankings.png`). These outputs reproduce the tables and figures of Chapter 4 of the thesis.
