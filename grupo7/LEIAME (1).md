# HO-341 · Trabalho final · Grupo 7

**Heterogeneidade da agricultura familiar** — microrregiões brasileiras, Censo
Agropecuário 2017 (IBGE), restrito aos estabelecimentos da agricultura familiar
(Tipologia, categoria 46304).

## Como rodar (em qualquer computador)

1. Tenha o **R 4.2 ou mais recente** e o RStudio.
2. **Abra o projeto** com duplo clique em `grupo7.Rproj`, na pasta principal (e
   não os scripts soltos). Todos os caminhos partem dessa pasta.
3. Rode tudo, de cima a baixo, por **um** dos dois caminhos abaixo. Os dois
   executam o mesmo código e gravam os mesmos resultados.

   **a)Arquivo único:** abra `code/Cod_inteiro_G7_versaoparcial.R` e rode de cima
   a baixo. Ele reúne os scripts 00 a 04 num só arquivo, mas **continua
   dependendo** de `code/config.R` e da pasta do projeto: não funciona sozinho,
   fora da pasta. 

   **b)  Scripts separados (recomendado para conferir cada etapa):**

   ```r
   source("code/rodar_tudo.R")
   ```

   ou abra cada script de `code/` na ordem (00 a 04) e rode com `Ctrl+Enter`.

Os dados já baixados estão em `data/bruto/`, e a coleta **não baixa de novo**
(`ATUALIZAR <- FALSE`): todos do grupo, e quem for conferir o trabalho, usam os
mesmos números da extração registrada em `data/bruto/extracao.csv`. Para baixar
outra vez do SIDRA, mude para `ATUALIZAR <- TRUE` em `code/01_coleta.R` (ou no
arquivo único). Isso substitui os dados e a data de extração, que é citada no
texto.

**Compartilhe a pasta inteira, com `data/bruto/` dentro.** Assim quem receber
não depende da internet nem do servidor do IBGE para reproduzir os resultados.
Não inclua `.RData` nem `.Rhistory`.

## Os scripts

| Script | O que faz | O que grava |
|---|---|---|
| `00_instalar_pacotes.R` | instala `tidyverse`, `sidrar` (≥ 0.5.1) e `scales` | — |
| `config.R` | pastas, especificação das consultas, UFs e rótulos (chamado pelos outros) | — |
| `01_coleta.R` | consulta o SIDRA pelo `sidrar`, por Grande Região, tudo como texto | `data/bruto/*.csv`, `data/bruto/extracao.csv` |
| `02_limpeza.R` | verificações de leitura, sinais, duplicatas, unidades, identificador e ausentes; construção das proporções | `data/microrregioes_af_2017.*`, `output/tabelas/limpeza_*.csv` |
| `03_descritiva_bivariada.R` | contexto, descritivas e análise bivariada | `output/tabelas/A_*, B_*, C_*`, `figs/*.png`, `output/sessao_R.txt` |
| `04_metadados.R` | confere, na API de agregados do IBGE, o nome de cada tabela, variável, unidade e categoria pedida | `output/tabelas/metadados_tabelas.csv` |
| `05_multivariada.R` | **trabalho final:** decomposição da variância por região, Pearson × Spearman, corte das microrregiões pequenas, ACP (Pearson e Spearman), Ward, perfis, robustez (k-médias e corte) e validação externa | `output/tabelas/E*`, `figs/E*` |
| `rodar_tudo.R` | roda os scripts 00 a 05 em sequência | — |
| `Cod_inteiro_G7_versaoparcial.R` | registro da **entrega parcial**: os scripts 00 a 04 num único arquivo, como estavam em 22/10 (ainda com os valores críticos, retirados no trabalho final) | os mesmos arquivos da parcial |

## Resultados gravados

| Arquivo | Conteúdo | Onde aparece no texto |
|---|---|---|
| `A_contexto_por_regiao.csv` | proporções agregadas por Grande Região | Tabela 1 |
| `A_media_x_agregado.csv` | média das microrregiões × agregado nacional | Seção 4 |
| `B_estatisticas_descritivas.csv` | n, média, DP, CV, quartis, assimetria | Tabela 2 |
| `B_mediana_por_regiao.csv` | mediana e IIQ por região | Seção 4 |
| `B_extremos_valor_producao.csv` | 10 maiores e 10 menores valores da produção | Seção 4 |
| `C1_correlacao_spearman.csv`, `C1_correlacao_pearson.csv` | matrizes de correlação (Pearson com o valor da produção em log) | Figura 1, Seção 5 |
| `C3_spearman_por_regiao.csv` | Spearman de cada fator com o valor da produção, por região | Tabela 3 |
| `C4_contingencia_regiao_quartil_vp.csv` | quartis do valor da produção × região (V de Cramér no console) | — |
| `figs/B3_caixas_por_regiao.png` | diagramas de caixa por região | Apêndice B (Figura 5) |
| `figs/C1_mapa_correlacao.png` | mapa de calor do Spearman | Figura 1 |
| `figs/B1_histogramas.png`, `B2_valor_producao_log.png`, `C2_dispersao_fatores_valor.png` | histogramas e dispersões | não entram no texto |
| `output/sessao_R.txt` | versões do R e dos pacotes usados | referências (R e sidrar) |

### Trabalho final (`05_multivariada.R`)

As decisões do grupo estão no topo do script: `CORTE_N_AF <- 300` (D4) e
`K_GRUPOS <- 4` (D6). A ACP principal usa a matriz de Pearson (D3), o
agrupamento usa as seis proporções padronizadas (D6), e o valor da produção só
entra na validação externa (D1). Não há testes de significância (D2): o Censo
é a população.

| Arquivo | Conteúdo | Onde entra |
|---|---|---|
| `E1_decomposicao_variancia_regiao.csv` | % da variância de cada variável entre e dentro das Grandes Regiões | Seção 4 |
| `E2_pearson_x_spearman.csv` | os 21 pares, Pearson e Spearman lado a lado | Seção 5 |
| `E2_financiamento_por_regiao.csv` | correlação do financiamento com cooperativismo e orientação, por região e sem o Sul | Seções 5 e 7 |
| `E3_microrregioes_excluidas.csv`, `E3_resumo_corte.csv`, `figs/E3_histograma_n_af.png` | as 7 microrregiões com menos de 300 estabelecimentos | Seção 6 (o histograma não entra no texto) |
| `E4_kmo.csv` | KMO geral e por variável | Seção 7 |
| `E4_acp_autovalores.csv`, `figs/E4_scree.png` | autovalores e variância explicada | Tabela 4 (o scree não entra no texto) |
| `E4_acp_cargas.csv`, `figs/E4_circulo_correlacoes.png` | cargas (correlação variável × componente) e comunalidades | Tabela 4 e Figura 2 |
| `E4_acp_escores.csv` | escores de cada microrregião em CP1 a CP3 | Seção 7 (microrregiões de maior escore no CP2) |
| `E5_*` | ACP pela matriz de Spearman e comparação das cargas | Seção 7 e Apêndice C (Tabela 8) |
| `E6_alturas_fusao.csv`, `E6_silhueta.csv`, `figs/E6_dendrograma.png` | escolha do número de grupos | Seção 8 e Figura 3 |
| `E6_grupo_de_cada_microrregiao.csv` | grupo de cada microrregião (1 = menor média em CP1) | Seção 8 (não reproduzido no texto) |
| `E7_perfil_dos_grupos.csv` | média de cada grupo nas seis proporções (pontos percentuais) | Tabela 5 |
| `E7_variancia_explicada_pelos_grupos.csv` | % da variância de cada fator entre os grupos | Tabela 5 (última coluna) |
| `E8_*` | concordância Ward × k-médias, com × sem o corte e Ward sobre os escores da ACP | Seções 6 e 8 |
| `E9_validacao_valor_producao.csv`, `figs/E9_valor_producao_por_grupo.png` | valor da produção por estabelecimento em cada grupo | Tabela 6 (o boxplot não entra no texto) |
| `E9_variancia_vp_grupos_x_regioes.csv` | quanto da variância do valor da produção explicam os grupos, as regiões, os dois juntos e os grupos descontada a média regional | Seção 9 |
| `E9_vp_grupo_por_regiao.csv` | mediana do valor da produção por grupo dentro de cada região | Tabela 7 |
| `E9_composicao_regional.csv`, `E9_grupos_por_uf.csv` | grupos × região e grupos × UF | Seção 8 |
| `figs/E10_grupos_plano_acp.png` | microrregiões no plano CP1 × CP2, coloridas por grupo | Figura 4 |

## Variáveis (Tabela 9 do roteiro)

| Nome na base | Tabela | Parâmetros (além de c829/46304) |
|---|---|---|
| `n_af` | 6778 | v183 |
| `energia` | 6778 | v183; c309/3011 (Tinham) |
| `proprietario` | 6778 | v183; c218/46503 (Proprietário(a)) |
| `cooperativa` | 6846 | v183; c12598/113455 (Cooperativa) |
| `orientacao` | 6779 | v183; c12567/113111 (Recebe) |
| `irrigacao` | 6857 | v2372 |
| `financiamento` | 6895 | v1990 |
| `valor_producao` | 6897 | v1999 |

Na base limpa, `p_*` são porcentagens sobre `n_af` (0 a 100) e `vp_estab` é o
valor da produção por estabelecimento da agricultura familiar, em mil reais.

## Decisões de limpeza (declaradas na entrega parcial)

- **Sinais do IBGE:** `-` vira 0 (zero absoluto); `X` (sigilo), `..` e `...`
  viram `NA`. Por isso a coleta pede `value_type = "character"`: lido como
  número, o `-` viraria `NA` sem aviso.
- **Ausentes:** ficam como `NA`, sem imputação; cada análise informa quantas
  microrregiões usou (`output/tabelas/limpeza_7_*.csv`).
- **Identificador:** código da microrregião do IBGE, 5 dígitos, como texto. O
  nome não é usado para cruzar.
- **Unidades:** contagens em "Unidades"; o valor da produção é convertido para
  mil reais conforme a unidade publicada.
- **Proporção agregada × média das microrregiões:** são coisas diferentes; as
  duas estão em `A_media_x_agregado.csv`.

## Se algo der errado

- *"Abra o projeto pelo arquivo grupo7.Rproj"*: o RStudio não está na pasta do
  projeto. Feche e abra pelo `grupo7.Rproj` da pasta principal.
- *Objeto não encontrado*: `Session > Restart R` e rode de cima a baixo.
- *A coleta falha* (só acontece com `ATUALIZAR <- TRUE`): o servidor do SIDRA
  pode estar lento. O script tenta de novo sozinho; se persistir, tente mais
  tarde.
- *Erro de certificado SSL no `04_metadados.R`*: abra no navegador a URL que o
  script mostra no console; o conteúdo é o mesmo.
