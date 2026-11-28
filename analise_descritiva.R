# ==============================================================================
# Técnicas em Pesquisa em Estatística - UFC
# Questionário para a Medição de Intenção de Permanência
# Yasmin Lopes Teixeira: estatísticas descritivas item a item, gráficos Likert
# empilhados e distribuição da intenção de permanência por semestre.
#
# Uso (terminal):  Rscript analise_descritiva.R respostasTPE.csv saida_descritiva
# Uso (RStudio):   ajuste 'arq' e 'pasta' abaixo e rode o script inteiro.
#
# Convenções (iguais às do Aguiar, conferidas contra a aba "Pontuação"):
#  * Pontuação 1 a 5 no sentido da FAVORABILIDADE: 5 = mais favorável à permanência.
#  * Itens de sentido negativo (Q23, Q48, Q49, Q50, Q51) já entram invertidos,
#    ou seja, a ordem dos rótulos em 'labs' abaixo é sempre do menos ao mais favorável.
#  * Q38 é condicional (só quem marcou "Sim" na Q37): as demais pessoas contam como
#    "não se aplica (filtro)" e não entram nas estatísticas dessa linha.
#  * Os 62 respondentes são mantidos (inclusive a 1ª resposta, de 07/10).
# ==============================================================================

# Garante leitura de acentos mesmo em sessões sem locale UTF-8 (ex.: servidores Linux).
if (!isTRUE(l10n_info()[["UTF-8"]]))
  suppressWarnings(try(Sys.setlocale("LC_CTYPE", "C.UTF-8"), silent = TRUE))

suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(readr)
  library(ggplot2); library(stringr); library(openxlsx)
})

args  <- commandArgs(trailingOnly = TRUE)
arq   <- if (length(args) >= 1) args[1] else "respostasTPE.csv"
pasta <- if (length(args) >= 2) args[2] else "saida_descritiva"
dir.create(pasta, showWarnings = FALSE, recursive = TRUE)

raw <- read_csv(arq, show_col_types = FALSE,
                col_types = cols(.default = col_character()))
stopifnot(nrow(raw) == 62)

# ------------------------------------------------------------------------------
# 1. Metadados dos 34 itens (ordem do formulário; n.º 1-34 = numeração do Mateus)
# ------------------------------------------------------------------------------
sat    <- c("Muito insatisfeito","Insatisfeito","Neutro","Satisfeito","Muito satisfeito")
bem    <- c("Muito mal","Mal","Neutro","Bem","Muito bem")
conc_r <- c("Concordo totalmente","Concordo","Neutro","Discordo","Discordo totalmente")
freq_r <- c("Muito frequentemente","Frequentemente","Às vezes","Raramente","Nunca")
prov   <- c("Muito improvável","Improvável","Neutro","Provável","Muito provável")
imp    <- c("Impacto muito negativo","Impacto negativo","Neutro","Impacto positivo","Impacto muito positivo")

DIM <- c("Integração acadêmica","Integração social","Satisfação com os serviços",
         "Comprometimento com a graduação","Comprometimento institucional",
         "Consciência acadêmica")

it <- function(q, d, curto, rev, labs) list(q = q, dim = DIM[d], curto = curto, rev = rev, labs = labs)
itens <- list(
  it(17,1,"Compreensão do raciocínio dos professores", FALSE, bem),
  it(18,1,"Satisfação com crescimento intelectual e motivação", FALSE, sat),
  it(19,1,"Satisfação com a qualidade do ensino", FALSE, sat),
  it(20,1,"Preocupação dos professores com seu crescimento", FALSE,
     c("Nada preocupados","Pouco preocupados","Moderadamente preocupados","Preocupados","Muito preocupados")),
  it(21,1,"Interesse nos assuntos das disciplinas", FALSE,
     c("Nada interessado","Pouco interessado","Moderadamente interessado","Interessado","Muito interessado")),
  it(22,1,"Conexão entre aulas e carreira futura", FALSE,
     c("Não enxerga conexão","Enxerga pouca conexão","Enxerga alguma conexão","Enxerga conexão","Enxerga total conexão")),
  it(23,1,"Professores impõem exigências irracionais (R)", TRUE, conc_r),
  it(24,1,"Satisfação com a interação com professores", FALSE, sat),
  it(25,2,"Impacto dos colegas: crescimento pessoal", FALSE, imp),
  it(26,2,"Impacto dos colegas: crescimento intelectual", FALSE, imp),
  it(27,2,"Sensação de pertencimento ao departamento", FALSE,
     c("Muito fraca","Fraca","Neutro","Forte","Muito forte")),
  it(28,2,"O que tem em comum com os colegas", FALSE,
     c("Nada em comum","Pouco em comum","Algo em comum","Bastante em comum","Muito em comum")),
  it(29,2,"Satisfação com a vida social", FALSE, sat),
  it(30,2,"Amigos próximos no departamento", FALSE,
     c("Nenhum ou quase nenhum","Poucos","Metade","A maioria","Todos ou quase todos")),
  it(31,2,"Impressão geral dos colegas", FALSE,
     c("Muito negativa","Negativa","Neutra","Positiva","Muito positiva")),
  it(32,2,"Uso de roupas com emblema da UFC/Estatística", FALSE,
     c("Nunca","Raramente","Às vezes","Frequentemente","Muito frequentemente")),
  it(33,3,"Satisfação com o acompanhamento acadêmico", FALSE, sat),
  it(34,3,"Comunicação de informações pelo departamento", FALSE, bem),
  it(35,3,"Facilidade de achar respostas às dúvidas", FALSE,
     c("Muito difícil","Difícil","Neutro","Fácil","Muito fácil")),
  it(36,3,"Poder de decisão (disciplinas, regras, matrícula)", FALSE,
     c("Nenhum poder","Pouco poder","Algum poder","Bastante poder","Muito poder")),
  it(38,3,"Atendimento às necessidades específicas (só Q37 = Sim)", FALSE, bem),
  it(39,3,"Justiça no tratamento dos alunos", FALSE,
     c("Muito injusto","Injusto","Neutro","Justo","Muito justo")),
  it(40,4,"Desapontamento de pessoas importantes se desistir", FALSE,
     c("Nada desapontados","Pouco desapontados","Moderadamente desapontados","Desapontados","Muito desapontados")),
  it(41,4,"Certeza de que vai se formar", FALSE,
     c("Nenhuma certeza","Pouca certeza","Alguma certeza","Muita certeza","Certeza total")),
  it(42,4,"Compromisso de terminar a graduação", FALSE,
     c("Muito fraco","Fraco","Neutro","Forte","Muito forte")),
  it(43,4,"Intenção de persistir na graduação", FALSE,
     c("Muito fraca","Fraca","Neutro","Forte","Muito forte")),
  it(44,4,"Suporte da família", FALSE,
     c("Nenhum suporte","Pouco suporte","Algum suporte","Bastante suporte","Muito suporte")),
  it(45,5,"Probabilidade de concluir Estatística na UFC", FALSE, prov),
  it(46,5,"Confiança de que este é o curso certo", FALSE,
     c("Nenhuma confiança","Pouca confiança","Alguma confiança","Bastante confiança","Muita confiança")),
  it(47,5,"Probabilidade de continuar no próximo semestre", FALSE, prov),
  it(48,5,"Frequência de pensar em sair do curso (R)", TRUE,
     c("Pensei muito frequentemente","Pensei frequentemente","Às vezes","Pensei raramente","Nunca pensei")),
  it(49,6,"Faltas sem motivo de saúde/evento UFC (R)", TRUE, freq_r),
  it(50,6,"Entrega de trabalhos fora do prazo (R)", TRUE, freq_r),
  it(51,6,"Desinteresse; faz o mínimo possível (R)", TRUE, conc_r)
)
meta <- tibble(
  n_rel  = seq_along(itens),
  q      = sapply(itens, `[[`, "q"),
  dim    = factor(sapply(itens, `[[`, "dim"), levels = DIM),
  curto  = sapply(itens, `[[`, "curto"),
  inv    = sapply(itens, `[[`, "rev"),
  ancora1 = sapply(itens, function(x) x$labs[1]),
  ancora5 = sapply(itens, function(x) x$labs[5])
) %>% mutate(Q = paste0("Q", q))
stopifnot(nrow(meta) == 34)

# ------------------------------------------------------------------------------
# 2. Recodificação (texto -> 1..5 no sentido da favorabilidade)
# ------------------------------------------------------------------------------
norm <- function(x) tolower(trimws(x))
cod <- sapply(seq_along(itens), function(i) {
  x <- trimws(raw[[itens[[i]]$q + 1]])          # coluna 1 = carimbo de data/hora
  x[x == ""] <- NA
  match(norm(x), norm(itens[[i]]$labs))
})
colnames(cod) <- meta$Q
# checagem: toda resposta preenchida deve ter sido reconhecida
for (i in seq_along(itens)) {
  x <- trimws(raw[[itens[[i]]$q + 1]]); x[x == ""] <- NA
  stopifnot(sum(!is.na(x)) == sum(!is.na(cod[, i])))
}
cod <- as.data.frame(cod)
cat("Q38: n válido =", sum(!is.na(cod$Q38)), "| em branco (filtro) =", sum(is.na(cod$Q38)), "\n")

# ------------------------------------------------------------------------------
# 3. Estatísticas descritivas item a item
# ------------------------------------------------------------------------------
resume <- function(v) {                     # v: vetor 1..5 (pode ter NA)
  na <- sum(is.na(v)); v <- v[!is.na(v)]; n <- length(v)
  tb <- tabulate(v, nbins = 5)
  c(n = n, na = na, setNames(tb, paste0("n", 1:5)),
    setNames(round(100 * tb / n, 1), paste0("p", 1:5)),
    media = mean(v), mediana = median(v), dp = sd(v), min = min(v), max = max(v))
}
desc <- bind_cols(meta %>% select(n_rel, Q, dim, curto, inv, ancora1, ancora5),
                  as_tibble(t(sapply(cod, resume))))
desc_pub <- desc %>%
  mutate(across(c(media, dp), ~ round(.x, 2)), mediana = round(mediana, 1))

# ------------------------------------------------------------------------------
# 4. Gráficos: barras 100% empilhadas por dimensão
# ------------------------------------------------------------------------------
pal <- c("1" = "#B2182B", "2" = "#EF8A62", "3" = "#D9D9D9", "4" = "#67A9CF", "5" = "#2166AC")
txtcol <- c("1" = "white", "2" = "black", "3" = "black", "4" = "black", "5" = "white")
leg <- c("1 (menos favorável)", "2", "3", "4", "5 (mais favorável)")

graf_dim <- function(d, arquivo) {
  dd <- desc %>% filter(dim == d)
  long <- dd %>%
    mutate(rotulo = str_wrap(paste0(Q, "  ", curto, ifelse(n < 62, paste0("  [n = ", n, "]"), "")), 44)) %>%
    select(rotulo, Q, p1:p5) %>%
    pivot_longer(p1:p5, names_to = "nivel", values_to = "pct") %>%
    mutate(nivel = factor(sub("p", "", nivel), levels = as.character(1:5)))
  ordem <- rev(unique(long$rotulo))
  long$rotulo <- factor(long$rotulo, levels = ordem)
  p <- ggplot(long, aes(x = pct, y = rotulo, fill = nivel)) +
    geom_col(position = position_stack(reverse = TRUE), width = 0.72, colour = "white", linewidth = 0.2) +
    geom_text(aes(label = ifelse(pct >= 6, paste0(round(pct), "%"), ""), colour = nivel),
              position = position_stack(vjust = 0.5, reverse = TRUE), size = 3.2, show.legend = FALSE) +
    scale_fill_manual(values = pal, labels = leg, name = NULL, drop = FALSE) +
    scale_colour_manual(values = txtcol) +
    scale_x_continuous(expand = expansion(mult = c(0, 0.03)), labels = function(x) paste0(x, "%")) +
    labs(title = d, x = "Percentual de respondentes", y = NULL,
         caption = "Escala 1 a 5 no sentido da favorabilidade à permanência; itens (R) têm escala invertida. Segmentos < 6% sem rótulo.") +
    theme_minimal(base_size = 11) +
    theme(legend.position = "bottom", panel.grid.major.y = element_blank(),
          plot.title = element_text(face = "bold"), plot.caption = element_text(size = 8, colour = "grey30"),
          axis.text.y = element_text(size = 9))
  h <- 1.8 + 0.62 * nrow(dd)
  ggsave(file.path(pasta, arquivo), p, width = 10, height = h, dpi = 200, bg = "white")
}
for (k in seq_along(DIM)) graf_dim(DIM[k], sprintf("fig_%d_%s.png", k,
          c("integracao_academica","integracao_social","satisfacao_servicos",
            "comprometimento_graduacao","comprometimento_institucional","consciencia_academica")[k]))

# ------------------------------------------------------------------------------
# 5. Intenção de permanência por semestre (Q4 só distingue 1º/2º e 3º/4º)
# ------------------------------------------------------------------------------
sem <- trimws(raw[[5]])                      # Q4
stopifnot(all(sem %in% c("1º ou 2º", "3º ou 4º")))
cod$sem <- factor(sem, levels = c("1º ou 2º", "3º ou 4º"))
n_sem <- table(cod$sem)
cat("Semestre:", paste(names(n_sem), n_sem, collapse = " | "), "\n")

itens_int <- c("Q45", "Q46", "Q47", "Q48")   # comprometimento institucional = intenção de permanência
por_sem <- bind_rows(lapply(itens_int, function(q) {
  g <- bind_rows(lapply(levels(cod$sem), function(s) {
    r <- resume(cod[[q]][cod$sem == s]); tibble(grupo = s, !!!as.list(r))
  }))
  tot <- tibble(grupo = "Total", !!!as.list(resume(cod[[q]])))
  bind_rows(g, tot) %>% mutate(Q = q, curto = meta$curto[meta$Q == q], .before = 1)
})) %>% mutate(across(c(media, dp), ~ round(.x, 2)))

graf_sem <- function() {
  long <- por_sem %>% filter(grupo != "Total") %>%
    mutate(item = str_wrap(paste0(Q, "  ", curto), 40),
           grupo_n = paste0(grupo, " (n = ", n, ")")) %>%
    select(item, grupo_n, p1:p5) %>%
    pivot_longer(p1:p5, names_to = "nivel", values_to = "pct") %>%
    mutate(nivel = factor(sub("p", "", nivel), levels = as.character(1:5)),
           item = factor(item, levels = unique(item)),
           grupo_n = factor(grupo_n, levels = rev(unique(grupo_n))))   # 1º/2º no topo
  p <- ggplot(long, aes(x = pct, y = grupo_n, fill = nivel)) +
    geom_col(position = position_stack(reverse = TRUE), width = 0.7, colour = "white", linewidth = 0.2) +
    geom_text(aes(label = ifelse(pct >= 6, paste0(round(pct), "%"), ""), colour = nivel),
              position = position_stack(vjust = 0.5, reverse = TRUE), size = 3.2, show.legend = FALSE) +
    facet_wrap(~ item, ncol = 1) +
    scale_fill_manual(values = pal, labels = leg, name = NULL, drop = FALSE) +
    scale_colour_manual(values = txtcol) +
    scale_x_continuous(expand = expansion(mult = c(0, 0.03)), labels = function(x) paste0(x, "%")) +
    labs(title = "Intenção de permanência por semestre", x = "Percentual dentro do grupo", y = NULL,
         caption = "Itens do comprometimento institucional (Q45 a Q48). Descritivo: o grupo de 3º ou 4º semestre tem apenas 7 respondentes.") +
    theme_minimal(base_size = 11) +
    theme(legend.position = "bottom", panel.grid.major.y = element_blank(),
          plot.title = element_text(face = "bold"), strip.text = element_text(face = "bold", hjust = 0),
          plot.caption = element_text(size = 8, colour = "grey30"))
  ggsave(file.path(pasta, "fig_7_intencao_por_semestre.png"), p, width = 10, height = 8.6, dpi = 200, bg = "white")
}
graf_sem()

# Índices por dimensão (média dos itens; serviços sem a Q38) por semestre
dims_itens <- list(
  `Integração acadêmica`            = paste0("Q", 17:24),
  `Integração social`               = paste0("Q", 25:32),
  `Satisfação com os serviços`      = c("Q33","Q34","Q35","Q36","Q39"),
  `Comprometimento com a graduação` = paste0("Q", 40:44),
  `Comprometimento institucional`   = paste0("Q", 45:48),
  `Consciência acadêmica`           = paste0("Q", 49:51))
idx <- as.data.frame(lapply(dims_itens, function(qs) rowMeans(cod[, qs])))
names(idx) <- names(dims_itens)
resume_idx <- function(v) tibble(n = length(v), media = round(mean(v), 2), dp = round(sd(v), 2),
                                 mediana = round(median(v), 2), min = round(min(v), 2), max = round(max(v), 2))
dim_sem <- bind_rows(lapply(names(dims_itens), function(d) {
  bind_rows(lapply(c(levels(cod$sem), "Total"), function(s) {
    v <- if (s == "Total") idx[[d]] else idx[[d]][cod$sem == s]
    bind_cols(tibble(Dimensão = d, `n.º de itens` = length(dims_itens[[d]]), Grupo = s), resume_idx(v))
  }))
}))

# ------------------------------------------------------------------------------
# 6. Exportação
# ------------------------------------------------------------------------------
tab_item <- desc_pub %>%
  transmute(`Q` = Q, `N.º (Mateus)` = n_rel, Dimensão = dim, Item = curto,
            `Invertido (R)` = ifelse(inv, "sim", "não"),
            n = n, `Não se aplica / em branco` = na,
            `% 1` = p1, `% 2` = p2, `% 3` = p3, `% 4` = p4, `% 5` = p5,
            Média = media, Mediana = mediana, DP = dp, Mín = min, Máx = max,
            `Rótulo 1` = ancora1, `Rótulo 5` = ancora5)
tab_freq <- desc %>% transmute(Q, Item = curto, n, n1, n2, n3, n4, n5)

wb <- createWorkbook()
estilo <- createStyle(textDecoration = "bold", fgFill = "#DDEBF7", border = "bottom", wrapText = TRUE, valign = "center")
add <- function(nome, df) {
  addWorksheet(wb, nome); writeData(wb, nome, df, headerStyle = estilo)
  setColWidths(wb, nome, cols = seq_len(ncol(df)), widths = "auto"); freezePane(wb, nome, firstRow = TRUE)
}
add("Descritivas_item", tab_item)
add("Frequencias_absolutas", tab_freq)
add("Intencao_por_semestre", por_sem %>% select(Q, curto, grupo, n, n1:n5, p1:p5, media, mediana, dp, min, max))
add("Dimensoes_por_semestre", dim_sem)
saveWorkbook(wb, file.path(pasta, "tabelas_yasmin.xlsx"), overwrite = TRUE)
write_csv(tab_item, file.path(pasta, "descritivas_item_a_item.csv"))
write_csv(por_sem,  file.path(pasta, "intencao_por_semestre.csv"))
write_csv(dim_sem,  file.path(pasta, "dimensoes_por_semestre.csv"))

cat("\n== DESCRITIVAS ITEM A ITEM ==\n"); print(as.data.frame(tab_item[, 1:17]), row.names = FALSE)
cat("\n== INTENÇÃO POR SEMESTRE ==\n"); print(as.data.frame(por_sem %>% select(Q, grupo, n, p1:p5, media, mediana, dp)), row.names = FALSE)
cat("\n== DIMENSÕES POR SEMESTRE ==\n"); print(as.data.frame(dim_sem), row.names = FALSE)
cat("\nArquivos salvos em:", normalizePath(pasta), "\n")