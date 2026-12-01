# Renda relativa, composição racial e trabalho doméstico no Brasil

**A diferença de renda de um casal explica a divisão do trabalho doméstico?**

Trabalho da disciplina Economia do Trabalho, Ciências Econômicas (UFSC).
Autores: Camila Sousa, Andrei Lima e Willian Reis Bagatini.

O projeto estima, com os microdados da PNAD Contínua 2022, como as horas de trabalho doméstico de esposas e maridos variam com a participação do marido na renda do casal, com a composição racial do casal e com a escolaridade.

## Dados

- **Fonte:** IBGE, PNAD Contínua anual, 5ª visita, 2022. O download é feito pelo próprio script, com o pacote [`PNADcIBGE`](https://cran.r-project.org/package=PNADcIBGE).
- **Amostra:** casais heterossexuais (responsável e cônjuge), os dois com 20 a 64 anos, com renda do trabalho do casal positiva. Ficam só pessoas brancas, pardas e pretas, como em Tomás e Silveira (2025).
- **Variável explicada:** horas semanais de afazeres domésticos e/ou cuidados de pessoas (V4121B).
- **Ponderação:** pesos amostrais (V1032) e desenho amostral completo (estratos e UPAs), com erros-padrão por linearização de Taylor (pacote `survey`).

## Modelo

MQO ponderado pelo desenho amostral, estimado separadamente para as horas das **esposas** e dos **maridos**:

```
horas = composição racial × anos de estudo (da própria pessoa)
      + idade + diferença de idade do casal
      + s + s² + renda do casal
      + crianças de 0–1, 2–4, 5–9 e 10–14 anos
      + horas de trabalho pago, desocupado e fora da força de trabalho (dos dois)
      + urbano + região
```

| Variável | Definição | Fonte |
|---|---|---|
| `s_marido` (s) | Renda do trabalho do marido ÷ renda do trabalho do casal (0 a 1) | VD4019 |
| `composicao` | 9 combinações de cor ou raça do casal; referência: homem branco + mulher branca | V2010 |
| `estudo` | Anos de estudo da própria pessoa | VD3005 |
| `renda_total` | Renda do trabalho do casal, em R$ mil por mês | VD4019 |
| `horas_trab` | Horas habituais de trabalho pago | VD4031 |
| `desocupado`, `fora_ft` | Situação na força de trabalho | VD4002, VD4001 |
| `regiao` | Grande região; referência: Sudeste | UF |

A renda relativa entra com o termo ao quadrado para permitir uma relação em U, como em Bittman et al. (2003). A interação entre composição racial e escolaridade segue Tomás e Silveira (2025).

## Principais resultados

Amostra: 53.926 casais. Saída completa em [`resultados_modelos_2022.txt`](trabalho_domestico_pnadc/resultados_final/resultados_modelos_2022.txt).

**1. Renda relativa: U para as esposas, quase reta para os maridos.** As horas domésticas da esposa são mínimas (21,1 h por semana) quando o marido tem cerca de 43% da renda do casal e voltam a subir quando ela ganha mais que ele (23,2 h quando ela ganha toda a renda). As do marido caem pouco, de 12,1 h para 9,5 h.

![Horas domésticas previstas de esposas e maridos pela participação do marido na renda](trabalho_domestico_pnadc/graficos_final/grafico_horas_por_renda_2022.png)

**2. Raça e escolaridade: o estudo reduz mais o trabalho doméstico das mulheres brancas.** Cada ano de estudo reduz 0,32 h por semana as horas da esposa do casal branco e só 0,07 h no casal pardo + parda; no casal preto + preta, não reduz. Com ensino superior, as esposas dos casais preto + preta e preto + parda fazem cerca de 2 h a mais que a do casal branco.

![Diferença nas horas domésticas da esposa em relação ao casal branco, por escolaridade](trabalho_domestico_pnadc/graficos_final/grafico_diferenca_vs_casal_branco_esposas_2022.png)

**3. Trabalho doméstico e remunerado.** As esposas fazem mais que o dobro das horas domésticas dos maridos (medianas de 20 h e 8 h), e os maridos concentram as horas de trabalho remunerado.

![Horas de trabalho doméstico e remunerado de esposas e maridos](trabalho_domestico_pnadc/boxplots_final/boxplot_1b_sexo_domestico_e_remunerado_2022.png)

Os demais boxplots (por raça, composição racial, escolaridade e renda relativa) estão em [`boxplots_final/`](trabalho_domestico_pnadc/boxplots_final).

## Como rodar

1. Abra `trabalho_domestico_modelo.R` no RStudio.
2. Clique em **Source**.

Na primeira execução, o script instala os pacotes que faltarem (`PNADcIBGE`, `dplyr`, `tidyr`, `ggplot2`, `scales`, `survey`) e baixa os microdados, o que pode levar alguns minutos.

## Saídas

Todas ficam em `trabalho_domestico_pnadc/`:

| Arquivo | Conteúdo |
|---|---|
| `graficos_final/grafico_horas_por_renda_2022.png` | Horas previstas de esposas e maridos pela participação do marido na renda, com o ponto mínimo das esposas |
| `graficos_final/grafico_diferenca_vs_casal_branco_esposas_2022.png` | Diferença nas horas das esposas em relação ao casal branco, por escolaridade, com o IC de 95% da diferença |
| `graficos_final/grafico_horas_por_estudo_esposas_2022.png` | Horas previstas da esposa por anos de estudo nos casais branco, pardo e preto, com o efeito de cada ano de estudo e o teste de que ele é zero |
| `resultados_final/resultados_modelos_2022.txt` | Saída dos dois modelos, testes de Wald e valores dos gráficos |
| `graficos_slides/` | Os gráficos usados na apresentação, gerados pelo script sem título e no formato de cada slide (inclui a versão com só três composições raciais) |
| `boxplots_final/` | Sete boxplots descritivos (por sexo; horas de trabalho doméstico e de trabalho remunerado lado a lado; raça; composição racial; escolaridade; renda relativa, para o trabalho doméstico e para o remunerado) e suas estatísticas |

Os gráficos e resultados da última execução estão neste repositório, nessa mesma pasta. Os microdados baixados (pasta `dados/`) não fazem parte do repositório.

## Referências

- BITTMAN, M.; ENGLAND, P.; SAYER, L.; FOLBRE, N.; MATHESON, G. When does gender trump money? Bargaining and time in household work. *American Journal of Sociology*, v. 109, n. 1, p. 186–214, 2003.
- BRINES, J. Economic dependency, gender, and the division of labor at home. *American Journal of Sociology*, v. 100, n. 3, p. 652–688, 1994.
- LUMLEY, T. *Complex Surveys: A Guide to Analysis Using R*. Hoboken: Wiley, 2010.
- SILVA, P. L. N.; PESSOA, D. G. C.; LILA, M. F. Análise estatística de dados da PNAD: incorporando a estrutura do plano amostral. *Ciência & Saúde Coletiva*, v. 7, n. 4, p. 659–670, 2002.
- TOMÁS, M. C.; SILVEIRA, L. S. Unpaid domestic labor exchange? An analysis of interracial unions in Brazil. *Perspectivas Sociais*, v. 11, n. 2, 2025.
