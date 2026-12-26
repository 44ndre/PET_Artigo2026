library(tidyverse)
library(readxl)
library(DescTools)
library(survey)
library(here)

onda1 <- read_xlsx(
  here("data", "survey-text-clean-20260413 (2).xlsx")
)

onda2 <- read_xlsx(
  here("data", "PET politico 2026_2 (respostas).xlsx")
)

# Funcoes de apoio -----------------------------------------------

set.seed(2026)
saida <- "resultados_trajetorias"
dir.create(saida, showWarnings = FALSE)

normaliza_id <- function(x) {
  x <- str_trim(as.character(x))
  x <- str_remove(x, "\\.0+$")
  na_if(x, "")
}
normaliza_texto <- function(x) {
  x <- str_to_lower(as.character(x))
  iconv(x, from = "UTF-8", to = "ASCII//TRANSLIT", sub = "")
}
classifica_voto <- function(x) {
  t <- normaliza_texto(x)
  case_when(
    is.na(t) ~ NA_character_,
    str_detect(t, "lula") ~ "Lula",
    str_detect(t, "samara") ~ "Samara",
    str_detect(t, "nulo|branco|absten") ~ "Nulo/Branco/Abstencao",
    str_detect(t, "nao sei|nenhum|nao quero|quero responder") ~ "Indeciso",
    TRUE ~ "Outros"
  )
}
# P-valores e medias com dados ausentes tratados por analise completa.
resumo_num <- function(d, var, grupo = "trajetoria") {
  d %>% group_by(.data[[grupo]]) %>%
    summarise(n = sum(!is.na(.data[[var]])),
              media = if (all(is.na(.data[[var]]))) NA_real_ else mean(.data[[var]], na.rm = TRUE),
              dp = if (sum(!is.na(.data[[var]])) < 2) NA_real_ else sd(.data[[var]], na.rm = TRUE),
              mediana = if (all(is.na(.data[[var]]))) NA_real_ else median(.data[[var]], na.rm = TRUE),
              q1 = if (all(is.na(.data[[var]]))) NA_real_ else unname(quantile(.data[[var]], .25, na.rm = TRUE)),
              q3 = if (all(is.na(.data[[var]]))) NA_real_ else unname(quantile(.data[[var]], .75, na.rm = TRUE)),
              .groups = "drop")
}

salvar <- function(d, nome) write.csv(d, file.path(saida, nome), row.names = FALSE, na = "")
registrar <- function(nome, texto) {
  cat("\n", paste(rep("=", 60), collapse = ""), "\n", nome, "\n", sep = "")
  cat(paste(texto, collapse = "\n"), "\n")
  cat(paste0(nome, "\n", paste(texto, collapse = "\n"), "\n"), file = file.path(saida, "resultados_testes.txt"), append = TRUE)
}
# Testes por grupos: Kruskal-Wallis e pares Mann-Whitney/Wilcoxon
# com correcao de Holm (p bruto e ajustado), incluindo efeito rank-biserial.
testes_numericos <- function(d, variavel, etiqueta = variavel) {
  dados <- d %>% select(trajetoria, valor = all_of(variavel)) %>%
    filter(!is.na(trajetoria), !is.na(valor))
  salvar(resumo_num(d, variavel), paste0("resumo_", variavel, ".csv"))
  grupos <- split(dados$valor, dados$trajetoria)
  grupos <- grupos[lengths(grupos) >= 2]
  if (length(grupos) < 2) return(invisible(NULL))
  kw <- kruskal.test(grupos)
  n <- sum(lengths(grupos)); k <- length(grupos)
  epsilon2 <- max(0, (unname(kw$statistic) - k + 1) / (n - k))
  global <- data.frame(variavel = variavel, n = n, k = k,
                       estatistica_H = unname(kw$statistic), gl = unname(kw$parameter),
                       p = kw$p.value, epsilon2 = epsilon2)
  salvar(global, paste0("kruskal_", variavel, ".csv"))
  registrar(etiqueta, capture.output(print(global)))
  pares <- combn(names(grupos), 2, simplify = FALSE)
  comparacoes <- purrr::map_dfr(pares, function(par) {
    x <- grupos[[par[1]]]; y <- grupos[[par[2]]]
    teste <- wilcox.test(x, y, exact = FALSE, correct = TRUE)
    # Efeito rank-biserial: 2*U/(n1*n2)-1; positivo = grupo1 maior.
    U <- unname(teste$statistic)
    data.frame(variavel = variavel, grupo1 = par[1], grupo2 = par[2],
               n1 = length(x), n2 = length(y), media1 = mean(x), media2 = mean(y),
               diferenca_medias = mean(x) - mean(y), U = U,
               rank_biserial = 2 * U / (length(x) * length(y)) - 1,
               p_bruto = teste$p.value)
  }) %>% mutate(p_holm = p.adjust(p_bruto, method = "holm"))
  salvar(comparacoes, paste0("pares_", variavel, ".csv"))
  registrar(paste("Comparacoes:", etiqueta), capture.output(print(comparacoes, row.names = FALSE)))
  invisible(list(global = global, pares = comparacoes))
}


#importações e tal============
onda1 <- onda1 %>%
  mutate(id = normaliza_id(q40_numero_usp)) %>%
  filter(!is.na(id))
onda2 <- onda2 %>%
  mutate(id = normaliza_id(nusp)) %>%
  filter(!is.na(id))

# Checar duplicatas; primeira onda sem timestamp confiavel: ultima linha.
# Segunda onda: resposta mais recente por carimbo de data/hora.
duplicatas <- data.frame(
  onda = c("Primeira", "Segunda"),
  linhas_com_id = c(nrow(onda1), nrow(onda2)),
  ids_unicos = c(n_distinct(onda1$id), n_distinct(onda2$id)),
  linhas_duplicadas = c(sum(duplicated(onda1$id)), sum(duplicated(onda2$id)))
)
salvar(duplicatas, "auditoria_pareamento.csv") #skip


onda1 <- onda1 %>% group_by(id) %>% slice_tail(n = 1) %>% ungroup()
onda2 <- onda2 %>% arrange(desc(`Carimbo de data/hora`)) %>% distinct(id, .keep_all = TRUE)
stopifnot(!anyDuplicated(onda1$id), !anyDuplicated(onda2$id))
base <- inner_join(onda1, onda2, by = "id", relationship = "one-to-one")


# 2. Recodificar voto, ideologia e covariaveis -------------------
base <- base %>% mutate(
  voto1 = classifica_voto(q37_voto_presidencia_hipotetico),
  voto2 = classifica_voto(voto),
  trajetoria = if_else(is.na(voto1) | is.na(voto2), NA_character_,
                       paste(voto1, voto2, sep = " -> ")),
  ideologia1 = as.numeric(str_extract(as.character(q35_posicao_espectro_politico), "^[0-9]+")),
  ideologia2 = suppressWarnings(as.numeric(escala)),
  lula2 = suppressWarnings(as.numeric(escala_lula)),
  # Faixas ordinais; NA para nao resposta ou categoria nao identificada.
  renda = case_when(
    str_detect(q15_renda_familiar_mensal, fixed("Até R$ 2.000")) ~ 1,
    str_detect(q15_renda_familiar_mensal, fixed("De R$ 2.001")) ~ 2,
    str_detect(q15_renda_familiar_mensal, fixed("De R$ 4.001")) ~ 3,
    str_detect(q15_renda_familiar_mensal, fixed("De R$ 8.001")) ~ 4,
    str_detect(q15_renda_familiar_mensal, fixed("De R$ 15.001")) ~ 5,
    str_detect(q15_renda_familiar_mensal, fixed("Acima de R$ 30.000")) ~ 6,
    TRUE ~ NA_real_),
  auxilio = case_when(
    is.na(q26_situacao_auxilios_papfe) ~ NA_character_,
    str_detect(normaliza_texto(q26_situacao_auxilios_papfe), "solicitou e conseguiu") ~ "Recebe",
    TRUE ~ "Nao recebe"),
  escola = case_when(
    is.na(q18_tipo_ensino_medio) ~ NA_character_,
    str_detect(normaliza_texto(q18_tipo_ensino_medio), "so em escola\\(s\\) publica") ~ "Publica exclusiva",
    TRUE ~ "Outra/mista"),
  # Partido na segunda onda; a primeira onda pergunta apenas se algum partido representa suas ideias.
  partido2 = case_when(is.na(partido) | str_trim(as.character(partido)) == "" ~ NA_character_,
                       TRUE ~ str_trim(as.character(partido))),
  partido_representa1 = q34_partido_representa_ideias,
  # Mudanca: negativo = deslocamento para esquerda.
  delta_ideologia = ideologia2 - ideologia1,
  movimento = case_when(is.na(delta_ideologia) ~ NA_character_,
                        delta_ideologia < 0 ~ "Esquerda",
                        delta_ideologia == 0 ~ "Estavel",
                        TRUE ~ "Direita"),
  # Distancia positiva: respondente se considera a esquerda de Lula.
  distancia_lula = lula2 - ideologia2,
  distancia_categoria = case_when(
    is.na(distancia_lula) ~ NA_character_,
    distancia_lula >= 2 ~ "Respondente a esquerda de Lula (2+)",
    distancia_lula <= -2 ~ "Respondente a direita de Lula (2+)",
    TRUE ~ "Proximo de Lula (+/-1)"),
  distancia_absoluta = abs(distancia_lula)
)
for (v in c("ideologia1", "ideologia2", "lula2")) {
  invalido <- sum(!is.na(base[[v]]) & !(base[[v]] %in% 0:10))
  if (invalido > 0) warning(v, ": ", invalido, " valores fora de 0-10")
}


# 3. Trajetorias e amostra analitica ------------------------------
transicao <- base %>% count(voto1, voto2, name = "n") %>%
  group_by(voto1) %>% mutate(percentual_origem = 100 * n / sum(n)) %>% ungroup()
salvar(transicao, "matriz_transicao_voto.csv")
frequencias <- base %>% count(trajetoria, sort = TRUE, name = "n")
salvar(frequencias, "frequencias_trajetorias.csv")
registrar("Trajetorias", capture.output(print(frequencias, n = Inf)))
# Somente trajetorias com 3 ou mais pessoas para comparacoes globais.
grupos <- frequencias %>% filter(n >= 3, !is.na(trajetoria)) %>% pull(trajetoria)
analise <- base %>% filter(trajetoria %in% grupos)
registrar("Amostra de testes globais", paste("N =", nrow(analise), "; grupos:", paste(grupos, collapse = ", ")))
# Exportacao sem NUSP, data de nascimento, emails ou IDs pessoais.
salvar(base %>% select(voto1, voto2, trajetoria, ideologia1, ideologia2,
                       lula2, renda, auxilio, escola, partido2,
                       partido_representa1, delta_ideologia, movimento,
                       distancia_lula, distancia_absoluta, distancia_categoria),
       "base_pareada_anonima.csv")



# 4. Renda, ideologia, Lula: testes globais e pares ---------------
# Faixa de renda e tratada como ordinal, nao como renda em reais.
variaveis <- c("renda", "ideologia1", "ideologia2", "lula2",
               "delta_ideologia", "distancia_lula", "distancia_absoluta")
resultados <- lapply(variaveis, function(v) testes_numericos(analise, v))
names(resultados) <- variaveis


# 5. Variaveis categoricas: tabelas e qui-quadrado ----------------
# Se frequencias esperadas <5, qui-quadrado e apenas exploratorio.
# Para tabelas maiores, estimamos p por simulacao Monte Carlo.
teste_categorico <- function(d, var, titulo = var, B = 20000) {
  tab <- table(d$trajetoria, d[[var]], useNA = "no")
  salvar(as.data.frame.matrix(tab), paste0("contingencia_", var, ".csv"))
  if (nrow(tab) < 2 || ncol(tab) < 2) return(invisible(NULL))
  qui <- suppressWarnings(chisq.test(tab, correct = FALSE))
  sim <- suppressWarnings(chisq.test(tab, simulate.p.value = TRUE, B = B))
  cramerv <- sqrt(unname(qui$statistic) / (sum(tab) * min(nrow(tab)-1, ncol(tab)-1)))
  res <- data.frame(variavel = var, n = sum(tab), chi2 = unname(qui$statistic),
                    gl = unname(qui$parameter), p_assintotico = qui$p.value,
                    p_monte_carlo = sim$p.value, B = B,
                    menor_esperado = min(qui$expected), cramers_v = cramerv)
  salvar(res, paste0("teste_categorico_", var, ".csv"))
  registrar(titulo, c(capture.output(print(tab)), capture.output(print(res))))
  invisible(res)
}
teste_categorico(analise, "auxilio", "Auxilio PAPFE")
teste_categorico(analise, "escola", "Tipo de escola no ensino medio")
teste_categorico(analise, "movimento", "Movimento ideologico (esquerda/estavel/direita)")
teste_categorico(analise, "distancia_categoria", "Distancia categorica a Lula")



# 6. Partidos: categorias mais frequentes, restante como Outros --
# Resposta aberta na segunda onda: normalizamos maiusculas e espacos.
analise <- analise %>% mutate(partido_limpo = str_to_upper(str_squish(partido2)))
frequencia_partidos <- analise %>% count(partido_limpo, sort = TRUE)
salvar(frequencia_partidos, "partidos_frequencias.csv")
partidos_relevantes <- frequencia_partidos %>% filter(n >= 3, !is.na(partido_limpo)) %>% pull(partido_limpo)
analise <- analise %>% mutate(partido_grupo = case_when(
  is.na(partido_limpo) ~ NA_character_,
  partido_limpo %in% partidos_relevantes ~ partido_limpo,
  TRUE ~ "OUTROS"))
teste_categorico(analise, "partido_grupo", "Partido preferido na segunda onda")
teste_categorico(analise, "partido_representa1", "Partido representa ideias na primeira onda")

# 7. Hipoteses direcionadas: Samara -> Lula vs Samara -> Samara ---
# Evita misturar trajetorias com origens distintas.
samara <- base %>% filter(voto1 == "Samara", voto2 %in% c("Samara", "Lula"))
registrar("Subamostra Samara", paste("N =", nrow(samara),
                                     "; destino Lula =", sum(samara$voto2 == "Lula"),
                                     "; destino Samara =", sum(samara$voto2 == "Samara")))
# Fisher exato para contrastes 2x2. OR > 1 significa maior chance
# de migrar para Lula no grupo TRUE vs FALSE.
teste_fisher <- function(d, indicador, nome) {
  d <- d %>% filter(!is.na(.data[[indicador]]), !is.na(voto2))
  tab <- table(factor(d[[indicador]], levels = c(FALSE, TRUE)),
               factor(d$voto2 == "Lula", levels = c(FALSE, TRUE)))
  ft <- fisher.test(tab)
  res <- data.frame(hipotese = nome, n = sum(tab),
                    falso_samara = tab[1,1], falso_lula = tab[1,2],
                    verdadeiro_samara = tab[2,1], verdadeiro_lula = tab[2,2],
                    odds_ratio = unname(ft$estimate),
                    ic95_inf = ft$conf.int[1], ic95_sup = ft$conf.int[2],
                    p_fisher = ft$p.value)
  registrar(nome, capture.output(print(res)))
  res
}
samara <- samara %>% mutate(
  moveu_esquerda = if_else(is.na(delta_ideologia), NA, delta_ideologia < 0),
  moveu_direita = if_else(is.na(delta_ideologia), NA, delta_ideologia > 0),
  mais_esquerda_lula = if_else(is.na(distancia_lula), NA, distancia_lula >= 2),
  proximo_lula = if_else(is.na(distancia_lula), NA, abs(distancia_lula) <= 1))
hipoteses <- list(
  teste_fisher(samara, "moveu_esquerda", "Samara: deslocamento esquerda e migracao a Lula"),
  teste_fisher(samara, "moveu_direita", "Samara: deslocamento direita e migracao a Lula"),
  teste_fisher(samara, "mais_esquerda_lula", "Samara: a esquerda de Lula e migracao"),
  teste_fisher(samara, "proximo_lula", "Samara: proximidade a Lula e migracao"))
salvar(bind_rows(hipoteses) %>% mutate(p_holm = p.adjust(p_fisher, "holm")),
       "fisher_hipoteses_samara.csv")

# 8. Todos os nao-Lula inicialmente: destino Lula vs Samara ------
# Analise complementar; nao equivale a trajetoria Lula -> Samara.
nao_lula <- base %>% filter(voto1 != "Lula", voto2 %in% c("Lula", "Samara")) %>%
  mutate(moveu_esquerda = if_else(is.na(delta_ideologia), NA, delta_ideologia < 0),
         moveu_direita = if_else(is.na(delta_ideologia), NA, delta_ideologia > 0),
         mais_esquerda_lula = if_else(is.na(distancia_lula), NA, distancia_lula >= 2),
         proximo_lula = if_else(is.na(distancia_lula), NA, abs(distancia_lula) <= 1))
hipoteses2 <- list(
  teste_fisher(nao_lula, "moveu_esquerda", "Nao-Lula: esquerda e destino Lula"),
  teste_fisher(nao_lula, "moveu_direita", "Nao-Lula: direita e destino Lula"),
  teste_fisher(nao_lula, "mais_esquerda_lula", "Nao-Lula: esquerda de Lula e destino Lula"),
  teste_fisher(nao_lula, "proximo_lula", "Nao-Lula: proximidade a Lula e destino Lula"))
salvar(bind_rows(hipoteses2) %>% mutate(p_holm = p.adjust(p_fisher, "holm")),
       "fisher_hipoteses_nao_lula.csv")

# 9. Comparacoes focais continuas, com ajuste Holm ---------------
# Compara grupos de origem Samara diretamente, sem categorizar escalas.
comparacoes_samara <- purrr::map_dfr(c("ideologia1", "ideologia2", "lula2",
                                       "delta_ideologia", "distancia_lula", "renda"), function(v) {
                                         sub <- samara %>% filter(!is.na(.data[[v]]))
                                         x <- sub[[v]][sub$voto2 == "Lula"]
                                         y <- sub[[v]][sub$voto2 == "Samara"]
                                         if (length(x) < 2 || length(y) < 2) return(NULL)
                                         w <- wilcox.test(x, y, exact = FALSE, correct = TRUE)
                                         data.frame(variavel = v, n_lula = length(x), n_samara = length(y),
                                                    media_lula = mean(x), media_samara = mean(y),
                                                    diferenca_medias = mean(x) - mean(y),
                                                    W = unname(w$statistic), p_bruto = w$p.value)
                                       }) %>% mutate(p_holm = p.adjust(p_bruto, method = "holm"))
salvar(comparacoes_samara, "comparacoes_focais_samara.csv")
registrar("Comparacoes focais Samara", capture.output(print(comparacoes_samara)))

# 10. Graficos simples -------------------------------------------
g1 <- analise %>% filter(!is.na(delta_ideologia)) %>%
  ggplot(aes(x = trajetoria, y = delta_ideologia)) +
  geom_boxplot(outlier.shape = NA) + geom_jitter(width = .12, alpha = .6) +
  geom_hline(yintercept = 0, linetype = "dashed") + coord_flip() +
  labs(x = "Trajetoria", y = "Variacao da ideologia (onda 2 - onda 1)",
       title = "Mudanca ideologica por trajetoria") + theme_minimal()
ggsave(file.path(saida, "grafico_mudanca_ideologica.png"), g1, width = 10, height = 6, dpi = 160)
g2 <- analise %>% filter(!is.na(distancia_lula)) %>%
  ggplot(aes(x = trajetoria, y = distancia_lula)) +
  geom_boxplot(outlier.shape = NA) + geom_jitter(width = .12, alpha = .6) +
  geom_hline(yintercept = 0, linetype = "dashed") + coord_flip() +
  labs(x = "Trajetoria", y = "Posicao atribuida a Lula - posicao propria",
       title = "Distancia ideologica percebida em relacao a Lula") + theme_minimal()
ggsave(file.path(saida, "grafico_distancia_lula.png"), g2, width = 10, height = 6, dpi = 160)

# 11. Auditoria e encerramento -----------------------------------
registrar("Observacoes metodologicas", c(
  "Analise de respondentes pareados; nao e amostra representativa.",
  "Kruskal-Wallis testa diferencas de distribuicao; Mann-Whitney compara postos.",
  "Pares corrigidos por Holm dentro de cada variavel; testes globais sao exploratorios.",
  "Hipoteses focais Fisher corrigidas por Holm em cada familia.",
  "P de Monte Carlo para tabelas esparsas (semente 2026; B=20000).",
  "Partido preferido da segunda onda nao e longitudinalmente comparavel com a pergunta binaria da primeira.",
  "Distancia de Lula e voto final sao medidos simultaneamente: nao inferir causalidade.",
  "Grupos pequenos e empates nas escalas limitam a potencia dos testes.",
  "Nao existe comparacao Lula -> Samara se nao houver casos pareados nessa trajetoria."
))
cat("\nConcluido. Resultados em:", normalizePath(saida), "\n")

