# ---------------------------------------------------------------------------
# HO-341 - Grupo 7: Heterogeneidade da agricultura familiar
# 05_multivariada.R - trabalho final: correcoes da devolutiva, ACP,
# agrupamento (Ward), robustez e validacao externa
#
# Roda depois de 02_limpeza.R (usa a base limpa). Grava tudo com prefixo E*
# em output/tabelas/ e figs/, para nao misturar com os resultados da parcial.
# ---------------------------------------------------------------------------
if (!file.exists("grupo7.Rproj") && file.exists("../grupo7.Rproj")) setwd("..")
source("code/config.R")

# 'cluster' vem com o R (pacote recomendado); instala so se faltar
if (!requireNamespace("cluster", quietly = TRUE)) install.packages("cluster")
library(cluster)

arquivo_base <- file.path(pastas["dados"], "microrregioes_af_2017.rds")
if (!file.exists(arquivo_base)) stop("Falta a base limpa. Rode antes code/02_limpeza.R.")
micro <- readRDS(arquivo_base)

# =============================================================================
# DECISOES DO GRUPO (reuniao de 23/11). Para testar outra escolha, mude aqui.
# =============================================================================
CORTE_N_AF <- 300   # D4: microrregioes com menos estabelecimentos da AF saem
                    #     da etapa multivariada (Secoes 6 a 9); as Secoes 4 e 5
                    #     continuam com as 558
K_GRUPOS   <- 4     # D6: numero de grupos do Ward (ver E6_silhueta e E6_alturas)
# D3: a ACP principal usa a matriz de Pearson (= ACP das variaveis padronizadas,
#     o mesmo espaco em que o Ward agrupa); a de Spearman vai para o apendice.
# D6: o agrupamento usa as seis proporcoes padronizadas, nao os escores da ACP.
# D1: o valor da producao por estabelecimento NAO entra na ACP nem no
#     agrupamento. E so validacao externa (Secao 9), para evitar circularidade.

FATORES <- c("p_cooperativa", "p_orientacao", "p_financiamento",
             "p_energia", "p_proprietario", "p_irrigacao")

# Arredonda as colunas numericas antes de gravar (CSV mais legivel no Excel)
arred <- function(tab, dig = 3) mutate(tab, across(where(is.double), ~ round(.x, dig)))

# Parte da variancia de y explicada por uma classificacao g (eta ao quadrado):
# soma dos quadrados ENTRE as classes / soma dos quadrados TOTAL. E uma medida
# descritiva da populacao (D2): nao ha teste nem p-valor.
eta2 <- function(y, g) {
  ok <- !is.na(y) & !is.na(g); y <- y[ok]; g <- g[ok]
  entre <- sum(tapply(y, g, function(z) length(z) * (mean(z) - mean(y))^2))
  entre / sum((y - mean(y))^2)
}

# =============================================================================
# E1. DECOMPOSICAO DA VARIANCIA POR REGIAO (corrige a Secao 4)
# =============================================================================
# Quanto da variacao entre microrregioes se deve a diferencas ENTRE as cinco
# Grandes Regioes, e quanto e variacao DENTRO delas. Base: as 558.
decomp <- tibble(var = VARS_ANALISE) |>
  mutate(rotulo = ROTULOS[var],
         entre_regioes_pct = map_dbl(var, ~ 100 * eta2(micro[[.x]], micro$regiao)),
         dentro_regioes_pct = 100 - entre_regioes_pct) |>
  arred(1)
print(decomp)
salvar_tab(decomp, "E1_decomposicao_variancia_regiao")

# =============================================================================
# E2. PEARSON x SPEARMAN, PAR A PAR (corrige a Secao 5)
# =============================================================================
# Mesma convencao da parcial (C1): no Pearson o valor da producao entra em log.
dados_cor <- micro |> select(all_of(VARS_ANALISE)) |> mutate(vp_estab = log(vp_estab))
rp <- cor(dados_cor, use = "pairwise.complete.obs", method = "pearson")
rs <- cor(dados_cor, use = "pairwise.complete.obs", method = "spearman")
pares <- which(upper.tri(rp), arr.ind = TRUE)
comparacao <- tibble(var1 = ROTULOS[rownames(rp)[pares[, 1]]],
                     var2 = ROTULOS[colnames(rp)[pares[, 2]]],
                     pearson = rp[pares], spearman = rs[pares]) |>
  mutate(diferenca = pearson - spearman) |>
  arrange(desc(abs(diferenca))) |>
  arred(2)
print(comparacao, n = Inf)
salvar_tab(comparacao, "E2_pearson_x_spearman")
# O que olhar: os pares com o valor da producao tem diferenca pequena (a
# "mesma historia" vale ai); os pares com o financiamento nao.

# De onde vem a diferenca no financiamento? Correlacao por regiao e sem o Sul.
recorte <- function(r) {
  if (r == "Brasil") micro
  else if (r == "Brasil sem o Sul") filter(micro, regiao != "Sul")
  else filter(micro, regiao == r)
}
fin_cor <- function(d, x, metodo) cor(d$p_financiamento, d[[x]], method = metodo)
fin_regiao <- tibble(regiao = c(levels(factor(micro$regiao)), "Brasil sem o Sul", "Brasil")) |>
  mutate(n = map_int(regiao, ~ nrow(recorte(.x))),
         coop_pearson  = map_dbl(regiao, ~ fin_cor(recorte(.x), "p_cooperativa", "pearson")),
         coop_spearman  = map_dbl(regiao, ~ fin_cor(recorte(.x), "p_cooperativa", "spearman")),
         orient_pearson = map_dbl(regiao, ~ fin_cor(recorte(.x), "p_orientacao", "pearson")),
         orient_spearman= map_dbl(regiao, ~ fin_cor(recorte(.x), "p_orientacao", "spearman"))) |>
  arred(2)
print(fin_regiao)
salvar_tab(fin_regiao, "E2_financiamento_por_regiao")

# =============================================================================
# E3. MICRORREGIOES COM POUCOS ESTABELECIMENTOS (D4)
# =============================================================================
pequenas <- micro |>
  filter(n_af < CORTE_N_AF) |>
  select(cod_micro, nome_micro, uf, regiao, n_af) |>
  arrange(n_af) |>
  mutate(degrau_pp = round(100 / n_af, 2))   # quanto 1 estabelecimento move a proporcao
print(pequenas)
salvar_tab(pequenas, "E3_microrregioes_excluidas")

resumo_corte <- tibble(
  corte = CORTE_N_AF,
  microrregioes_excluidas = nrow(pequenas),
  microrregioes_mantidas = sum(micro$n_af >= CORTE_N_AF),
  estab_excluidos = sum(pequenas$n_af),
  pct_estab_af_brasil = 100 * sum(pequenas$n_af) / sum(micro$n_af),
  menor_mantida = min(micro$n_af[micro$n_af >= CORTE_N_AF])
) |> arred(3)
print(resumo_corte)
salvar_tab(resumo_corte, "E3_resumo_corte")

graf_hist <- ggplot(micro, aes(n_af)) +
  geom_histogram(bins = 50, fill = "grey60", colour = "white") +
  geom_vline(xintercept = CORTE_N_AF, linetype = "dashed") +
  scale_x_log10(labels = scales::label_number(big.mark = ".", decimal.mark = ",")) +
  labs(x = "Estabelecimentos da agricultura familiar na microrregião (escala log)",
       y = "Microrregiões",
       caption = paste0("Fonte: IBGE, Censo Agropecuário 2017. Linha tracejada: corte em ",
                        CORTE_N_AF, " estabelecimentos."))
salvar_fig(graf_hist, "E3_histograma_n_af", largura = 8, altura = 4.5)

# Base da etapa multivariada
base <- micro |> filter(n_af >= CORTE_N_AF)
if (anyNA(base[FATORES])) stop("Ha ausentes nos fatores da base multivariada.")
Z <- scale(base[FATORES])   # padronizacao: media 0, desvio-padrao 1

# =============================================================================
# E4. ACP PRINCIPAL: matriz de Pearson (Secoes 6 e 7)
# =============================================================================
R <- cor(base[FATORES])

# KMO (Kaiser-Meyer-Olkin): compara as correlacoes com as correlacoes parciais.
# Descritivo; acima de 0,6 a reducao de dimensao faz sentido.
kmo <- function(R) {
  P <- solve(R); A <- -P / sqrt(outer(diag(P), diag(P)))   # correlacoes parciais
  diag(A) <- 0; R0 <- R; diag(R0) <- 0
  list(geral = sum(R0^2) / (sum(R0^2) + sum(A^2)),
       por_var = colSums(R0^2) / (colSums(R0^2) + colSums(A^2)))
}
k <- kmo(R)
tab_kmo <- tibble(var = c("Geral", ROTULOS[FATORES]), kmo = c(k$geral, k$por_var)) |> arred(2)
print(tab_kmo)
salvar_tab(tab_kmo, "E4_kmo")

acp <- prcomp(base[FATORES], center = TRUE, scale. = TRUE)
# Convencao de sinal: em cada componente, a variavel de maior carga fica
# positiva (o sinal de um autovetor e arbitrario e muda entre programas).
sinal <- apply(acp$rotation, 2, function(a) sign(a[which.max(abs(a))]))
acp$rotation <- sweep(acp$rotation, 2, sinal, "*")
acp$x        <- sweep(acp$x, 2, sinal, "*")

autoval <- acp$sdev^2
tab_autoval <- tibble(componente = paste0("CP", seq_along(autoval)),
                      autovalor = autoval,
                      variancia_pct = 100 * autoval / sum(autoval),
                      acumulada_pct = cumsum(variancia_pct)) |> arred(2)
print(tab_autoval)
salvar_tab(tab_autoval, "E4_acp_autovalores")

# Cargas = correlacao entre a variavel e o componente (autovetor x raiz do autovalor)
cargas <- sweep(acp$rotation, 2, acp$sdev, "*")
N_CP <- sum(autoval > 1)   # criterio de Kaiser; conferir com o scree
tab_cargas <- as_tibble(cargas[, 1:3], rownames = "var") |>
  mutate(var = ROTULOS[var],
         comunalidade = rowSums(cargas[, 1:N_CP, drop = FALSE]^2)) |> arred(2)
print(tab_cargas)
salvar_tab(tab_cargas, "E4_acp_cargas")

escores <- base |>
  select(cod_micro, nome_micro, uf, regiao) |>
  bind_cols(as_tibble(acp$x[, 1:3]))
salvar_tab(arred(escores), "E4_acp_escores")

graf_scree <- ggplot(tab_autoval, aes(seq_along(autovalor), autovalor)) +
  geom_line() + geom_point(size = 2) +
  geom_hline(yintercept = 1, linetype = "dashed") +
  scale_x_continuous(breaks = seq_along(autoval), labels = tab_autoval$componente) +
  labs(x = NULL, y = "Autovalor",
       caption = "Fonte: IBGE, Censo Agropecuário 2017. Linha tracejada: critério de Kaiser (autovalor = 1).")
salvar_fig(graf_scree, "E4_scree", largura = 6, altura = 4)

circulo <- tibble(t = seq(0, 2 * pi, length.out = 200))
graf_circ <- ggplot() +
  geom_path(data = circulo, aes(cos(t), sin(t)), colour = "grey70") +
  geom_hline(yintercept = 0, colour = "grey85") + geom_vline(xintercept = 0, colour = "grey85") +
  geom_segment(data = as_tibble(cargas, rownames = "var"),
               aes(0, 0, xend = PC1, yend = PC2),
               arrow = arrow(length = unit(0.2, "cm"))) +
  geom_text(data = as_tibble(cargas, rownames = "var"),
            aes(PC1 + 0.03, PC2, label = ROTULOS[var],
                vjust = ifelse(PC2 >= -0.05, -0.6, 1.4)), hjust = 0, size = 3.2) +
  coord_equal(xlim = c(-1.1, 1.9), ylim = c(-1.1, 1.1)) +
  labs(x = sprintf("CP1 (%.1f%%)", tab_autoval$variancia_pct[1]),
       y = sprintf("CP2 (%.1f%%)", tab_autoval$variancia_pct[2]),
       caption = "Fonte: IBGE, Censo Agropecuário 2017. Setas: correlação de cada variável com CP1 e CP2.")
salvar_fig(graf_circ, "E4_circulo_correlacoes", largura = 7, altura = 6)

# =============================================================================
# E5. ACP ALTERNATIVA: matriz de Spearman (apendice; D3)
# =============================================================================
S <- cor(base[FATORES], method = "spearman")
eig_s <- eigen(S)
vet_s <- eig_s$vectors
vet_s <- sweep(vet_s, 2, apply(vet_s, 2, function(a) sign(a[which.max(abs(a))])), "*")
cargas_s <- sweep(vet_s, 2, sqrt(eig_s$values), "*")
dimnames(cargas_s) <- list(FATORES, paste0("PC", seq_along(FATORES)))

tab_autoval_s <- tibble(componente = paste0("CP", seq_along(eig_s$values)),
                        autovalor = eig_s$values,
                        variancia_pct = 100 * eig_s$values / sum(eig_s$values),
                        acumulada_pct = cumsum(variancia_pct)) |> arred(2)
salvar_tab(tab_autoval_s, "E5_acp_spearman_autovalores")

comp_cargas <- tibble(var = ROTULOS[FATORES],
                      CP1_pearson = cargas[FATORES, 1], CP1_spearman = cargas_s[, 1],
                      CP2_pearson = cargas[FATORES, 2], CP2_spearman = cargas_s[, 2]) |> arred(2)
print(tab_autoval_s); print(comp_cargas)
salvar_tab(comp_cargas, "E5_comparacao_cargas_pearson_spearman")
# O que olhar: a linha do financiamento. Se a carga dele em CP1 cai do Pearson
# para o Spearman, parte da associacao do credito com a dimensao organizacional
# vem de um bloco de microrregioes (o Sul), e nao de toda a distribuicao.

# =============================================================================
# E6. AGRUPAMENTO HIERARQUICO: Ward sobre as seis proporcoes padronizadas
# =============================================================================
d <- dist(Z, method = "euclidean")
ward <- hclust(d, method = "ward.D2")

# Escolha do k: (a) saltos nas alturas de fusao; (b) silhueta media
alturas <- tibble(k_antes = 2:10, altura_fusao = rev(ward$height)[1:9]) |>
  mutate(salto = altura_fusao - lead(altura_fusao)) |> arred(2)
silh <- tibble(k = 2:8) |>
  mutate(silhueta_media = map_dbl(k, ~ mean(silhouette(cutree(ward, .x), d)[, "sil_width"])),
         menor_grupo = map_int(k, ~ min(table(cutree(ward, .x))))) |> arred(3)
print(alturas); print(silh)
salvar_tab(alturas, "E6_alturas_fusao")
salvar_tab(silh, "E6_silhueta")
# Leitura: altura_fusao na linha k_antes = 4 e o custo de juntar 4 grupos em 3.

# Numera os grupos pela media do CP1 (1 = menor), para a numeracao nao depender
# da ordem em que o hclust os encontra.
g_bruto <- cutree(ward, K_GRUPOS)
ordem <- rank(tapply(acp$x[, 1], g_bruto, mean))
base$grupo <- factor(ordem[g_bruto])

png(file.path(pastas["figs"], "E6_dendrograma.png"), width = 9, height = 5.5,
    units = "in", res = 300)
plot(ward, labels = FALSE, hang = -1, main = "", sub = "", xlab = "",
     ylab = "Altura de fusão (Ward)")
rect.hclust(ward, k = K_GRUPOS, border = "grey30")
mtext("Fonte: IBGE, Censo Agropecuário 2017.", side = 1, line = 1, adj = 1, cex = 0.8)
dev.off()

grupos <- base |> select(cod_micro, nome_micro, uf, regiao, n_af, grupo)
salvar_tab(grupos, "E6_grupo_de_cada_microrregiao")

# =============================================================================
# E7. PERFIL DE CADA GRUPO, nas proporcoes originais (pontos percentuais)
# =============================================================================
perfil <- base |>
  group_by(grupo) |>
  summarise(microrregioes = n(), estab_af = sum(n_af),
            across(all_of(FATORES), mean), .groups = "drop") |>
  mutate(grupo = as.character(grupo)) |>
  bind_rows(base |> summarise(grupo = "Base (551)", microrregioes = n(), estab_af = sum(n_af),
                              across(all_of(FATORES), mean))) |>
  mutate(pct_estab_af = 100 * estab_af / sum(base$n_af), .after = estab_af) |>
  arred(1)
print(perfil, width = Inf)
salvar_tab(perfil, "E7_perfil_dos_grupos")

# Que fatores mais distinguem os grupos? Parcela da variancia de cada fator
# que se deve as diferencas entre os grupos (eta ao quadrado). Ultima coluna
# da Tabela 5 do texto.
dist_fatores <- tibble(var = ROTULOS[FATORES],
                       entre_grupos_pct = map_dbl(FATORES, ~ 100 * eta2(base[[.x]], base$grupo))) |>
  arred(1)
print(dist_fatores)
salvar_tab(dist_fatores, "E7_variancia_explicada_pelos_grupos")

# =============================================================================
# E8. ROBUSTEZ: k-medias e corte
# =============================================================================
# (a) k-medias partindo dos centroides do Ward: sem sorteio, o resultado e o
# mesmo em qualquer computador.
centros <- apply(Z, 2, function(z) tapply(z, base$grupo, mean))
km <- kmeans(Z, centers = centros, iter.max = 100)
conc_km <- table(Ward = base$grupo, kmedias = km$cluster)
print(conc_km)
salvar_tab(as_tibble(as.data.frame.matrix(conc_km), rownames = "grupo_ward"),
           "E8_concordancia_ward_kmedias")

# Associa cada grupo de uma particao ao grupo da outra com que mais coincide
concordancia <- function(tab) sum(apply(tab, 1, max)) / sum(tab)

# (b) Ward sem o corte (as 558 microrregioes; nao ha ausentes nos seis fatores)
base_sem <- micro |> filter(if_all(all_of(FATORES), ~ !is.na(.x)))
g_sem <- cutree(hclust(dist(scale(base_sem[FATORES])), "ward.D2"), K_GRUPOS)
comum <- inner_join(select(base, cod_micro, grupo),
                    tibble(cod_micro = base_sem$cod_micro, grupo_sem_corte = g_sem),
                    by = "cod_micro")
conc_corte <- table(com_corte = comum$grupo, sem_corte = comum$grupo_sem_corte)
print(conc_corte)
salvar_tab(as_tibble(as.data.frame.matrix(conc_corte), rownames = "grupo_com_corte"),
           "E8_concordancia_com_sem_corte")

robustez <- tibble(
  verificacao = c("Ward x k-medias", "Ward com corte x Ward sem corte"),
  microrregioes = c(sum(conc_km), sum(conc_corte)),
  concordancia_pct = 100 * c(concordancia(conc_km), concordancia(conc_corte))
) |> arred(1)
print(robustez)
salvar_tab(robustez, "E8_resumo_robustez")

# (c) Sensibilidade ao espaco do agrupamento: Ward sobre os escores da ACP.
# Aqui a correspondencia e um a um (cada grupo de uma particao so pode
# corresponder a um grupo da outra), testando as 24 permutacoes possiveis.
permutacoes <- function(v) {
  if (length(v) <= 1) return(list(v))
  do.call(c, lapply(seq_along(v), function(i)
    lapply(permutacoes(v[-i]), function(p) c(v[i], p))))
}
concordancia_1a1 <- function(tab) {
  max(sapply(permutacoes(seq_len(ncol(tab))),
             function(p) sum(tab[cbind(seq_len(nrow(tab)), p)]))) / sum(tab)
}
g_cp2 <- cutree(hclust(dist(acp$x[, 1:2]), "ward.D2"), K_GRUPOS)
g_cp3 <- cutree(hclust(dist(acp$x[, 1:3]), "ward.D2"), K_GRUPOS)
sens_espaco <- tibble(
  espaco = c("Escores CP1 e CP2", "Escores CP1 a CP3"),
  concordancia_pct = 100 * c(concordancia_1a1(table(base$grupo, g_cp2)),
                             concordancia_1a1(table(base$grupo, g_cp3)))) |>
  arred(1)
print(sens_espaco)
salvar_tab(sens_espaco, "E8_sensibilidade_espaco_agrupamento")

# =============================================================================
# E9. VALIDACAO EXTERNA: valor da producao por estabelecimento (Secao 9)
# =============================================================================
# O valor da producao nao entrou no agrupamento. Se os grupos, formados so com
# os fatores estruturais, se ordenam no valor da producao, os fatores
# acompanham a escala economica (D1: eixo de escala, nao de excedente).
validacao <- base |>
  group_by(grupo) |>
  summarise(microrregioes = n(),
            media = mean(vp_estab), q1 = quantile(vp_estab, 0.25),
            mediana = median(vp_estab), q3 = quantile(vp_estab, 0.75),
            agregado = sum(valor_producao) / sum(n_af), .groups = "drop") |>
  arred(1)
print(validacao)
salvar_tab(validacao, "E9_validacao_valor_producao")

# Quanto os grupos acrescentam a divisao regional: grupos, regioes, os dois
# juntos e os grupos depois de descontar a media de cada regiao.
vp_sem_media_regional <- base$vp_estab - ave(base$vp_estab, base$regiao)
eta_vp <- tibble(classificacao = c("Grupos (Ward)", "Grandes Regiões",
                                   "Regiões e grupos juntos",
                                   "Grupos, descontada a média de cada região"),
                 variancia_vp_explicada_pct = 100 * c(
                   eta2(base$vp_estab, base$grupo),
                   eta2(base$vp_estab, base$regiao),
                   eta2(base$vp_estab, interaction(base$regiao, base$grupo, drop = TRUE)),
                   eta2(vp_sem_media_regional, base$grupo))) |>
  arred(1)
print(eta_vp)
salvar_tab(eta_vp, "E9_variancia_vp_grupos_x_regioes")

# Mediana do valor da producao por grupo dentro de cada regiao (Tabela 7)
vp_grupo_regiao <- base |>
  group_by(grupo, regiao) |>
  summarise(microrregioes = n(), mediana_vp = median(vp_estab), .groups = "drop") |>
  arred(1)
print(vp_grupo_regiao, n = Inf)
salvar_tab(vp_grupo_regiao, "E9_vp_grupo_por_regiao")

comp_reg <- base |> count(grupo, regiao) |>
  pivot_wider(names_from = regiao, values_from = n, values_fill = 0)
print(comp_reg)
salvar_tab(comp_reg, "E9_composicao_regional")

comp_uf <- base |> count(uf, grupo) |>
  pivot_wider(names_from = grupo, values_from = n, values_fill = 0, names_prefix = "grupo_")
salvar_tab(comp_uf, "E9_grupos_por_uf")

graf_vp <- ggplot(base, aes(grupo, vp_estab)) +
  geom_boxplot(fill = "grey85", outlier.size = 0.8) +
  scale_y_log10(labels = scales::label_number(big.mark = ".", decimal.mark = ",")) +
  labs(x = "Grupo", y = "Valor da produção por estab. (mil R$, log)",
       caption = "Fonte: IBGE, Censo Agropecuário 2017. O valor da produção não entrou na formação dos grupos.")
salvar_fig(graf_vp, "E9_valor_producao_por_grupo", largura = 7, altura = 4.5)

# =============================================================================
# E10. GRUPOS NO PLANO DAS DUAS PRIMEIRAS COMPONENTES
# =============================================================================
plano <- bind_cols(base |> select(grupo), as_tibble(acp$x[, 1:2]))
centroides <- plano |> group_by(grupo) |> summarise(PC1 = mean(PC1), PC2 = mean(PC2))
graf_plano <- ggplot(plano, aes(PC1, PC2, colour = grupo)) +
  geom_hline(yintercept = 0, colour = "grey85") + geom_vline(xintercept = 0, colour = "grey85") +
  geom_point(alpha = 0.6, size = 1.3) +
  geom_label(data = centroides, aes(label = grupo), size = 4, show.legend = FALSE) +
  labs(x = sprintf("CP1 (%.1f%%)", tab_autoval$variancia_pct[1]),
       y = sprintf("CP2 (%.1f%%)", tab_autoval$variancia_pct[2]),
       colour = "Grupo",
       caption = "Fonte: IBGE, Censo Agropecuário 2017. Rótulos: centroide de cada grupo.")
salvar_fig(graf_plano, "E10_grupos_plano_acp", largura = 8, altura = 5.5)

writeLines(capture.output(sessionInfo()), file.path("output", "sessao_R.txt"))
message("Pronto. Tabelas E* em output/tabelas/ e figuras E* em figs/.")
