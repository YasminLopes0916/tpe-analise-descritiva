# Análise Descritiva — Questionário de Intenção de Permanência (UFC)

Script em R para a **análise exploratória descritiva** do *Questionário para a
Medição de Intenção de Permanência*, aplicado a 62 estudantes de Estatística
da UFC (1º ao 4º semestre, coleta de 07 a 31 de outubro de 2026).

Trabalho da disciplina **Técnicas em Pesquisa em Estatística — UFC**.

---

## 📋 Sobre este repositório

Este repositório contém:

| Ficheiro | Descrição |
|---|---|
| `analise_descritiva.R` | Script completo em R (estatísticas descritivas item a item, gráficos Likert empilhados, distribuição por semestre) |
| `respostasTPE.csv` | Base de respostas (62 respondentes) — *ver nota de privacidade abaixo* |
| `relatorio/TPE_Descritiva.pdf` | Relatório descritivo produzido a partir deste script |
| `saida_descritiva/` | Pasta gerada automaticamente ao rodar o script (tabelas `.xlsx`/`.csv` e figuras `.png`) |

A análise é **exclusivamente descritiva** (sem testes de hipóteses) e cobre:

- **34 itens de escala** (Q17 a Q51, sem a pergunta-filtro Q37);
- distribuição percentual por ponto da escala + média, mediana, DP, mínimo e máximo;
- 6 gráficos de barras 100% empilhadas (um por dimensão);
- intenção de permanência (Q45 a Q48) por semestre;
- índices por dimensão por semestre.

---

## Como replicar

### 1. Pré-requisitos

- **R 4.0+** (o relatório foi gerado com R 4.3.3)
- Pacotes: `dplyr`, `tidyr`, `readr`, `ggplot2`, `stringr`, `openxlsx`

Instala os pacotes numa sessão R:

```r
install.packages(c("dplyr", "tidyr", "readr", "ggplot2", "stringr", "openxlsx"))