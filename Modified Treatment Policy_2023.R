############### Trajetórias 2023 SB Pério ######################################


library(haven)

DF_2023 <- read_dta("C:/BACKUP 3/02 - PESQUISA - Atualizar/00 - ARTIGOS/SB Brasil 2023/XX - Artigo Inequidade Periodontal Diseases/01 - Análise/Trajetórias/banco_2023_i.dta")


# =============================================================================
# MTP (Modified Treatment Policy) - SB Brasil 2023  (versão 2: sem loop)
# Exposição: traj_2023 (1 = menor cobertura ... 4 = maior cobertura)
# Pacote: lmtp
# Cada análise é um bloco independente: copie e rode um de cada vez.
# =============================================================================

# ---- 0. Pacotes --------------------------------------------------------------
# install.packages("lmtp")
# install.packages("SuperLearner")

library(dplyr)
library(lmtp)
library(SuperLearner)

set.seed(123)

# ---- 1. Preparar o banco -----------------------------------------------------
# Tudo numérico (o lmtp não aceita factor). Região vira colunas 0/1.
df <- DF_2023 %>%
  select(regiao, capital, idade_cat, ibge, traj_2023,
         CPI_cat, PIP, CPI_cat_adolescentes_Sang, CPI_cat_adolescentes_Calc,
         peso2, wi_pesodel, raça, peso) %>%
  mutate(
    regiao    = as.numeric(as.character(regiao)),
    capital   = as.numeric(as.character(capital)),
    idade_cat = as.numeric(as.character(idade_cat)),
    traj_2023 = as.numeric(as.character(traj_2023)),
    CPI_cat   = as.numeric(as.character(CPI_cat)),
    PIP       = as.numeric(as.character(PIP)),
    CPI_cat_adolescentes_Sang = as.numeric(as.character(CPI_cat_adolescentes_Sang)),
    CPI_cat_adolescentes_Calc = as.numeric(as.character(CPI_cat_adolescentes_Calc)),
    reg2= as.numeric(regiao == 2),   # região 1 é a referência
    reg3 = as.numeric(regiao == 3),
    reg4 = as.numeric(regiao == 4),
    reg5 = as.numeric(regiao == 5),
    raça2= as.numeric(raça == 2),   # região 1 é a referência
    raça3 = as.numeric(raça == 3),
    raça4 = as.numeric(raça == 4),
    raça5 = as.numeric(raça == 5)
  )

# Conferir (desfechos precisam ser 0/1, traj_2023 de 1 a 4)
table(df$traj_2023, useNA = "ifany")
table(df$CPI_cat, useNA = "ifany")
table(df$PIP, useNA = "ifany")

# Covariáveis usadas no ajuste
covs <- c("reg2", "reg3", "reg4", "reg5", "capital")

# ---- 2. Regras das simulações (não precisa mexer) ----------------------------
sobe1  <- function(data, trt) { ifelse(data[[trt]] + 1 > 4, 4, data[[trt]] + 1) }  # todos sobem 1
sobe2  <- function(data, trt) { ifelse(data[[trt]] + 2 > 4, 4, data[[trt]] + 2) }  # todos sobem 2
todos4 <- function(data, trt) { rep(4, nrow(data)) }                               # todos na categoria 4


# =============================================================================
# ANÁLISE 1: PPD >= 4 mm | idade_cat == 2 | peso wi_pesodel
# =============================================================================
d <- df %>%
  filter(idade_cat == 2) %>%
  select(CPI_cat, traj_2023, reg2, reg3, reg4, reg5, capital, ibge, peso) %>%
  na.omit() %>%
  as.data.frame()
nrow(d)

obs <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat", baseline = covs,
                 shift = NULL, outcome_type = "binomial",
                 learners_outcome = "SL.glm", learners_trt = "SL.glm",
                 folds = 5, weights = d$peso)
s1 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat", baseline = covs,
                shift = sobe1, outcome_type = "binomial",
                learners_outcome = "SL.glm", learners_trt = "SL.glm",
                folds = 5,  weights = d$peso)
s2 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat", baseline = covs,
                shift = sobe2, outcome_type = "binomial",
                learners_outcome = "SL.glm", learners_trt = "SL.glm",
                folds = 5, weights = d$peso)
t4 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat", baseline = covs,
                shift = todos4, outcome_type = "binomial",
                learners_outcome = "SL.glm", learners_trt = "SL.glm",
                folds = 5, weights = d$peso)

# Prevalência em cada cenário
ppd2_prev <- rbind(data.frame(cenario = "Observado",  tidy(obs)),
                   data.frame(cenario = "Sobe 1",     tidy(s1)),
                   data.frame(cenario = "Sobe 2",     tidy(s2)),
                   data.frame(cenario = "Todos no 4", tidy(t4)))
# Diferença de prevalência e razão de prevalência (comparado ao observado)
ppd2_dif <- lmtp_contrast(s1, s2, t4, ref = obs, type = "additive")$estimates
ppd2_rp  <- lmtp_contrast(s1, s2, t4, ref = obs, type = "rr")$estimates
ppd2_dif$cenario <- c("Sobe 1", "Sobe 2", "Todos no 4")
ppd2_rp$cenario  <- c("Sobe 1", "Sobe 2", "Todos no 4")
ppd2_prev; ppd2_dif; ppd2_rp


# =============================================================================
# ANÁLISE 2: PPD >= 4 mm | idade_cat == 3 | peso wi_pesodel
# =============================================================================
d <- df %>%
  filter(idade_cat == 3) %>%
  select(CPI_cat, traj_2023, reg2, reg3, reg4, reg5, capital, ibge, peso) %>%
  na.omit() %>%
  as.data.frame()
nrow(d)

obs <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat", baseline = covs,
                 shift = NULL, outcome_type = "binomial",
                 learners_outcome = "SL.glm", learners_trt = "SL.glm",
                 folds = 5, weights = d$peso)
s1 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat", baseline = covs,
                shift = sobe1, outcome_type = "binomial",
                learners_outcome = "SL.glm", learners_trt = "SL.glm",
                folds = 5, weights = d$peso)
s2 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat", baseline = covs,
                shift = sobe2, outcome_type = "binomial",
                learners_outcome = "SL.glm", learners_trt = "SL.glm",
                folds = 5, weights = d$peso)
t4 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat", baseline = covs,
                shift = todos4, outcome_type = "binomial",
                learners_outcome = "SL.glm", learners_trt = "SL.glm",
                folds = 5, weights = d$peso)

ppd3_prev <- rbind(data.frame(cenario = "Observado",  tidy(obs)),
                   data.frame(cenario = "Sobe 1",     tidy(s1)),
                   data.frame(cenario = "Sobe 2",     tidy(s2)),
                   data.frame(cenario = "Todos no 4", tidy(t4)))
ppd3_dif <- lmtp_contrast(s1, s2, t4, ref = obs, type = "additive")$estimates
ppd3_rp  <- lmtp_contrast(s1, s2, t4, ref = obs, type = "rr")$estimates
ppd3_dif$cenario <- c("Sobe 1", "Sobe 2", "Todos no 4")
ppd3_rp$cenario  <- c("Sobe 1", "Sobe 2", "Todos no 4")
ppd3_prev; ppd3_dif; ppd3_rp


# =============================================================================
# ANÁLISE 3: PPD >= 4 mm | idade_cat == 4 | peso wi_pesodel
# =============================================================================
d <- df %>%
  filter(idade_cat == 4) %>%
  select(CPI_cat, traj_2023, reg2, reg3, reg4, reg5, capital, ibge, peso) %>%
  na.omit() %>%
  as.data.frame()
nrow(d)

obs <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat", baseline = covs,
                 shift = NULL, outcome_type = "binomial",
                 learners_outcome = "SL.glm", learners_trt = "SL.glm",
                 folds = 5, weights = d$peso)
s1 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat", baseline = covs,
                shift = sobe1, outcome_type = "binomial",
                learners_outcome = "SL.glm", learners_trt = "SL.glm",
                folds = 5, weights = d$peso)
s2 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat", baseline = covs,
                shift = sobe2, outcome_type = "binomial",
                learners_outcome = "SL.glm", learners_trt = "SL.glm",
                folds = 5, weights = d$peso)
t4 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat", baseline = covs,
                shift = todos4, outcome_type = "binomial",
                learners_outcome = "SL.glm", learners_trt = "SL.glm",
                folds = 5, weights = d$peso)

ppd4_prev <- rbind(data.frame(cenario = "Observado",  tidy(obs)),
                   data.frame(cenario = "Sobe 1",     tidy(s1)),
                   data.frame(cenario = "Sobe 2",     tidy(s2)),
                   data.frame(cenario = "Todos no 4", tidy(t4)))
ppd4_dif <- lmtp_contrast(s1, s2, t4, ref = obs, type = "additive")$estimates
ppd4_rp  <- lmtp_contrast(s1, s2, t4, ref = obs, type = "rr")$estimates
ppd4_dif$cenario <- c("Sobe 1", "Sobe 2", "Todos no 4")
ppd4_rp$cenario  <- c("Sobe 1", "Sobe 2", "Todos no 4")
ppd4_prev; ppd4_dif; ppd4_rp


# =============================================================================
# ANÁLISE 4: CAL >= 4 mm (PIP) | idade_cat == 3 | peso wi_pesodel
# =============================================================================
d <- df %>%
  filter(idade_cat == 3) %>%
  select(PIP, traj_2023, reg2, reg3, reg4, reg5, capital, ibge, peso) %>%
  na.omit() %>%
  as.data.frame()
nrow(d)

obs <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "PIP", baseline = covs,
                 shift = NULL, outcome_type = "binomial",
                 learners_outcome = "SL.glm", learners_trt = "SL.glm",
                 folds = 5, weights = d$peso)
s1 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "PIP", baseline = covs,
                shift = sobe1, outcome_type = "binomial",
                learners_outcome = "SL.glm", learners_trt = "SL.glm",
                folds = 5, weights = d$peso)
s2 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "PIP", baseline = covs,
                shift = sobe2, outcome_type = "binomial",
                learners_outcome = "SL.glm", learners_trt = "SL.glm",
                folds = 5, weights = d$peso)
t4 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "PIP", baseline = covs,
                shift = todos4, outcome_type = "binomial",
                learners_outcome = "SL.glm", learners_trt = "SL.glm",
                folds = 5, weights = d$peso)

cal3_prev <- rbind(data.frame(cenario = "Observado",  tidy(obs)),
                   data.frame(cenario = "Sobe 1",     tidy(s1)),
                   data.frame(cenario = "Sobe 2",     tidy(s2)),
                   data.frame(cenario = "Todos no 4", tidy(t4)))
cal3_dif <- lmtp_contrast(s1, s2, t4, ref = obs, type = "additive")$estimates
cal3_rp  <- lmtp_contrast(s1, s2, t4, ref = obs, type = "rr")$estimates
cal3_dif$cenario <- c("Sobe 1", "Sobe 2", "Todos no 4")
cal3_rp$cenario  <- c("Sobe 1", "Sobe 2", "Todos no 4")
cal3_prev; cal3_dif; cal3_rp


# =============================================================================
# ANÁLISE 5: CAL >= 4 mm (PIP) | idade_cat == 4 | peso wi_pesodel
# =============================================================================
d <- df %>%
  filter(idade_cat == 4) %>%
  select(PIP, traj_2023, reg2, reg3, reg4, reg5, capital, ibge, peso) %>%
  na.omit() %>%
  as.data.frame()
nrow(d)

obs <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "PIP", baseline = covs,
                 shift = NULL, outcome_type = "binomial",
                 learners_outcome = "SL.glm", learners_trt = "SL.glm",
                 folds = 5, weights = d$peso)
s1 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "PIP", baseline = covs,
                shift = sobe1, outcome_type = "binomial",
                learners_outcome = "SL.glm", learners_trt = "SL.glm",
                folds = 5, weights = d$peso)
s2 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "PIP", baseline = covs,
                shift = sobe2, outcome_type = "binomial",
                learners_outcome = "SL.glm", learners_trt = "SL.glm",
                folds = 5, weights = d$peso)
t4 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "PIP", baseline = covs,
                shift = todos4, outcome_type = "binomial",
                learners_outcome = "SL.glm", learners_trt = "SL.glm",
                folds = 5, weights = d$peso)

cal4_prev <- rbind(data.frame(cenario = "Observado",  tidy(obs)),
                   data.frame(cenario = "Sobe 1",     tidy(s1)),
                   data.frame(cenario = "Sobe 2",     tidy(s2)),
                   data.frame(cenario = "Todos no 4", tidy(t4)))
cal4_dif <- lmtp_contrast(s1, s2, t4, ref = obs, type = "additive")$estimates
cal4_rp  <- lmtp_contrast(s1, s2, t4, ref = obs, type = "rr")$estimates
cal4_dif$cenario <- c("Sobe 1", "Sobe 2", "Todos no 4")
cal4_rp$cenario  <- c("Sobe 1", "Sobe 2", "Todos no 4")
cal4_prev; cal4_dif; cal4_rp


# =============================================================================
# ANÁLISE 6: Sangramento gengival | idade_cat == 1 | peso wi_pesodel
# =============================================================================
d <- df %>%
  filter(idade_cat == 1) %>%
  select(CPI_cat_adolescentes_Sang, traj_2023, reg2, reg3, reg4, reg5, capital, ibge, peso) %>%
  na.omit() %>%
  as.data.frame()
nrow(d)

obs <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat_adolescentes_Sang", baseline = covs,
                 shift = NULL, outcome_type = "binomial",
                 learners_outcome = "SL.glm", learners_trt = "SL.glm",
                 folds = 5, weights = d$peso)
s1 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat_adolescentes_Sang", baseline = covs,
                shift = sobe1, outcome_type = "binomial",
                learners_outcome = "SL.glm", learners_trt = "SL.glm",
                folds = 5, weights = d$peso)
s2 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat_adolescentes_Sang", baseline = covs,
                shift = sobe2, outcome_type = "binomial",
                learners_outcome = "SL.glm", learners_trt = "SL.glm",
                folds = 5, weights = d$peso)
t4 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat_adolescentes_Sang", baseline = covs,
                shift = todos4, outcome_type = "binomial",
                learners_outcome = "SL.glm", learners_trt = "SL.glm",
                folds = 5, weights = d$peso)

sang_prev <- rbind(data.frame(cenario = "Observado",  tidy(obs)),
                   data.frame(cenario = "Sobe 1",     tidy(s1)),
                   data.frame(cenario = "Sobe 2",     tidy(s2)),
                   data.frame(cenario = "Todos no 4", tidy(t4)))
sang_dif <- lmtp_contrast(s1, s2, t4, ref = obs, type = "additive")$estimates
sang_rp  <- lmtp_contrast(s1, s2, t4, ref = obs, type = "rr")$estimates
sang_dif$cenario <- c("Sobe 1", "Sobe 2", "Todos no 4")
sang_rp$cenario  <- c("Sobe 1", "Sobe 2", "Todos no 4")
sang_prev; sang_dif; sang_rp


# =============================================================================
# ANÁLISE 7: Cálculo | idade_cat == 1 | peso (como no seu Stata)
# =============================================================================
d <- df %>%
  filter(idade_cat == 1) %>%
  select(CPI_cat_adolescentes_Calc, traj_2023, reg2, reg3, reg4, reg5, capital, ibge, peso) %>%
  na.omit() %>%
  as.data.frame()
nrow(d)

obs <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat_adolescentes_Calc", baseline = covs,
                 shift = NULL, outcome_type = "binomial",
                 learners_outcome = "SL.glm", learners_trt = "SL.glm",
                 folds = 5, weights = d$peso)
s1 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat_adolescentes_Calc", baseline = covs,
                shift = sobe1, outcome_type = "binomial",
                learners_outcome = "SL.glm", learners_trt = "SL.glm",
                folds = 5, weights = d$peso)
s2 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat_adolescentes_Calc", baseline = covs,
                shift = sobe2, outcome_type = "binomial",
                learners_outcome = "SL.glm", learners_trt = "SL.glm",
                folds = 5, weights = d$peso)
t4 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat_adolescentes_Calc", baseline = covs,
                shift = todos4, outcome_type = "binomial",
                learners_outcome = "SL.glm", learners_trt = "SL.glm",
                folds = 5, weights = d$peso)

calc_prev <- rbind(data.frame(cenario = "Observado",  tidy(obs)),
                   data.frame(cenario = "Sobe 1",     tidy(s1)),
                   data.frame(cenario = "Sobe 2",     tidy(s2)),
                   data.frame(cenario = "Todos no 4", tidy(t4)))
calc_dif <- lmtp_contrast(s1, s2, t4, ref = obs, type = "additive")$estimates
calc_rp  <- lmtp_contrast(s1, s2, t4, ref = obs, type = "rr")$estimates
calc_dif$cenario <- c("Sobe 1", "Sobe 2", "Todos no 4")
calc_rp$cenario  <- c("Sobe 1", "Sobe 2", "Todos no 4")
calc_prev; calc_dif; calc_rp


# =============================================================================
# JUNTAR TUDO E SALVAR
# =============================================================================
ppd2_prev$analise <- "PPD>=4mm - idade_cat 2"
ppd3_prev$analise <- "PPD>=4mm - idade_cat 3"
ppd4_prev$analise <- "PPD>=4mm - idade_cat 4"
cal3_prev$analise <- "CAL>=4mm - idade_cat 3"
cal4_prev$analise <- "CAL>=4mm - idade_cat 4"
sang_prev$analise <- "Sangramento - idade_cat 1"
calc_prev$analise <- "Calculo - idade_cat 1"

ppd2_dif$analise <- "PPD>=4mm - idade_cat 2"
ppd3_dif$analise <- "PPD>=4mm - idade_cat 3"
ppd4_dif$analise <- "PPD>=4mm - idade_cat 4"
cal3_dif$analise <- "CAL>=4mm - idade_cat 3"
cal4_dif$analise <- "CAL>=4mm - idade_cat 4"
sang_dif$analise <- "Sangramento - idade_cat 1"
calc_dif$analise <- "Calculo - idade_cat 1"

ppd2_rp$analise <- "PPD>=4mm - idade_cat 2"
ppd3_rp$analise <- "PPD>=4mm - idade_cat 3"
ppd4_rp$analise <- "PPD>=4mm - idade_cat 4"
cal3_rp$analise <- "CAL>=4mm - idade_cat 3"
cal4_rp$analise <- "CAL>=4mm - idade_cat 4"
sang_rp$analise <- "Sangramento - idade_cat 1"
calc_rp$analise <- "Calculo - idade_cat 1"

tab_prev <- rbind(ppd2_prev, ppd3_prev, ppd4_prev, cal3_prev, cal4_prev, sang_prev, calc_prev)
tab_dif  <- rbind(ppd2_dif,  ppd3_dif,  ppd4_dif,  cal3_dif,  cal4_dif,  sang_dif,  calc_dif)
tab_rp   <- rbind(ppd2_rp,   ppd3_rp,   ppd4_rp,   cal3_rp,   cal4_rp,   sang_rp,   calc_rp)

tab_prev   # prevalência em cada cenário (estimate = prevalência)
tab_dif    # diferença de prevalência vs observado
tab_rp     # razão de prevalência vs observado

write.csv(tab_prev, "mtp_prevalencias.csv", row.names = FALSE)
write.csv(tab_dif,  "mtp_diferencas.csv",   row.names = FALSE)
write.csv(tab_rp,   "mtp_razoes.csv",       row.names = FALSE)


















################################################################################
################################################################################
################################################################################


#               AQUI VAMOS FAZER COMPARANDO POBRES E RICOS


################################################################################
################################################################################
################################################################################

############### Trajetórias 2023 SB Pério ######################################


library(haven)

DF_2023 <- read_dta("C:/BACKUP 3/02 - PESQUISA - Atualizar/00 - ARTIGOS/SB Brasil 2023/XX - Artigo Inequidade Periodontal Diseases/01 - Análise/Trajetórias/banco_2023_i.dta")


# =============================================================================
# MTP (Modified Treatment Policy) - SB Brasil 2023  (versão 2: sem loop)
# Exposição: traj_2023 (1 = menor cobertura ... 4 = maior cobertura)
# Pacote: lmtp
# Cada análise é um bloco independente: copie e rode um de cada vez.
# =============================================================================

# ---- 0. Pacotes --------------------------------------------------------------
# install.packages("lmtp")
# install.packages("SuperLearner")

library(dplyr)
library(lmtp)
library(SuperLearner)

set.seed(123)

# ---- 1. Preparar o banco -----------------------------------------------------
# Tudo numérico (o lmtp não aceita factor). Região vira colunas 0/1.
df <- DF_2023 %>%
  select(regiao, capital, idade_cat, ibge, traj_2023,
         CPI_cat, PIP, CPI_cat_adolescentes_Sang, CPI_cat_adolescentes_Calc,
         peso2, wi_pesodel, raça, peso, SES_adulto, SES_criança) %>%
  mutate(
    regiao    = as.numeric(as.character(regiao)),
    capital   = as.numeric(as.character(capital)),
    idade_cat = as.numeric(as.character(idade_cat)),
    traj_2023 = as.numeric(as.character(traj_2023)),
    CPI_cat   = as.numeric(as.character(CPI_cat)),
    PIP       = as.numeric(as.character(PIP)),
    CPI_cat_adolescentes_Sang = as.numeric(as.character(CPI_cat_adolescentes_Sang)),
    CPI_cat_adolescentes_Calc = as.numeric(as.character(CPI_cat_adolescentes_Calc)),
    reg2= as.numeric(regiao == 2),   # região 1 é a referência
    reg3 = as.numeric(regiao == 3),
    reg4 = as.numeric(regiao == 4),
    reg5 = as.numeric(regiao == 5),
    raça2= as.numeric(raça == 2),   # região 1 é a referência
    raça3 = as.numeric(raça == 3),
    raça4 = as.numeric(raça == 4),
    raça5 = as.numeric(raça == 5)
  )

# Conferir (desfechos precisam ser 0/1, traj_2023 de 1 a 4)
table(df$traj_2023, useNA = "ifany")
table(df$CPI_cat, useNA = "ifany")
table(df$PIP, useNA = "ifany")

# Covariáveis usadas no ajuste
covs <- c("reg2", "reg3", "reg4", "reg5", "capital")

# ---- 2. Regras das simulações (não precisa mexer) ----------------------------
sobe1  <- function(data, trt) { ifelse(data[[trt]] + 1 > 4, 4, data[[trt]] + 1) }  # todos sobem 1
sobe2  <- function(data, trt) { ifelse(data[[trt]] + 2 > 4, 4, data[[trt]] + 2) }  # todos sobem 2
#todos4 <- function(data, trt) { rep(4, nrow(data)) }                               # todos na categoria 4



##################### POBRES 0 e 1 quintil mais pobres #########################


# =============================================================================
# ANÁLISE 1: PPD >= 4 mm | idade_cat == 2 | peso wi_pesodel
# =============================================================================
d <- df %>%
  filter(idade_cat == 2, SES_criança %in% c(1, 2)) %>%
  select(CPI_cat, traj_2023, reg2, reg3, reg4, reg5, capital, ibge, peso) %>%
  na.omit() %>%
  as.data.frame()
nrow(d)

obs <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat", baseline = covs,
                 shift = NULL, outcome_type = "binomial",
                 learners_outcome = "SL.glm", learners_trt = "SL.glm",
                 folds = 5, weights = d$peso)
s1 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat", baseline = covs,
                shift = sobe1, outcome_type = "binomial",
                learners_outcome = "SL.glm", learners_trt = "SL.glm",
                folds = 5,  weights = d$peso)
s2 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat", baseline = covs,
                shift = sobe2, outcome_type = "binomial",
                learners_outcome = "SL.glm", learners_trt = "SL.glm",
                folds = 5, weights = d$peso)
#t4 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat", baseline = covs,
#                shift = todos4, outcome_type = "binomial",
#                learners_outcome = "SL.glm", learners_trt = "SL.glm",
#                folds = 5, weights = d$peso)

# Prevalência em cada cenário
ppd2_prev <- rbind(data.frame(cenario = "Observado",  tidy(obs)),
                   data.frame(cenario = "Sobe 1",     tidy(s1)),
                   data.frame(cenario = "Sobe 2",     tidy(s2)))
# Diferença de prevalência e razão de prevalência (comparado ao observado)
ppd2_dif <- lmtp_contrast(s1, s2, ref = obs, type = "additive")$estimates
ppd2_rp  <- lmtp_contrast(s1, s2, ref = obs, type = "rr")$estimates
ppd2_dif$cenario <- c("Sobe 1", "Sobe 2")
ppd2_rp$cenario  <- c("Sobe 1", "Sobe 2")
ppd2_prev; ppd2_dif; ppd2_rp


# =============================================================================
# ANÁLISE 2: PPD >= 4 mm | idade_cat == 3 | peso wi_pesodel
# =============================================================================
d <- df %>%
  filter(idade_cat == 3, SES_adulto %in% c(1, 2)) %>%
  select(CPI_cat, traj_2023, reg2, reg3, reg4, reg5, capital, ibge, peso) %>%
  na.omit() %>%
  as.data.frame()
nrow(d)

obs <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat", baseline = covs,
                 shift = NULL, outcome_type = "binomial",
                 learners_outcome = "SL.glm", learners_trt = "SL.glm",
                 folds = 5, weights = d$peso)
s1 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat", baseline = covs,
                shift = sobe1, outcome_type = "binomial",
                learners_outcome = "SL.glm", learners_trt = "SL.glm",
                folds = 5, weights = d$peso)
s2 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat", baseline = covs,
                shift = sobe2, outcome_type = "binomial",
                learners_outcome = "SL.glm", learners_trt = "SL.glm",
                folds = 5, weights = d$peso)
#t4 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat", baseline = covs,
#                shift = todos4, outcome_type = "binomial",
#                learners_outcome = "SL.glm", learners_trt = "SL.glm",
#                folds = 5, weights = d$peso)

ppd3_prev <- rbind(data.frame(cenario = "Observado",  tidy(obs)),
                   data.frame(cenario = "Sobe 1",     tidy(s1)),
                   data.frame(cenario = "Sobe 2",     tidy(s2)))
ppd3_dif <- lmtp_contrast(s1, s2, ref = obs, type = "additive")$estimates
ppd3_rp  <- lmtp_contrast(s1, s2, ref = obs, type = "rr")$estimates
ppd3_dif$cenario <- c("Sobe 1", "Sobe 2")
ppd3_rp$cenario  <- c("Sobe 1", "Sobe 2")
ppd3_prev; ppd3_dif; ppd3_rp


# =============================================================================
# ANÁLISE 3: PPD >= 4 mm | idade_cat == 4 | peso wi_pesodel
# =============================================================================
d <- df %>%
  filter(idade_cat == 4, SES_adulto %in% c(1, 2)) %>%
  select(CPI_cat, traj_2023, reg2, reg3, reg4, reg5, capital, ibge, peso) %>%
  na.omit() %>%
  as.data.frame()
nrow(d)

obs <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat", baseline = covs,
                 shift = NULL, outcome_type = "binomial",
                 learners_outcome = "SL.glm", learners_trt = "SL.glm",
                 folds = 5, weights = d$peso)
s1 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat", baseline = covs,
                shift = sobe1, outcome_type = "binomial",
                learners_outcome = "SL.glm", learners_trt = "SL.glm",
                folds = 5, weights = d$peso)
s2 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat", baseline = covs,
                shift = sobe2, outcome_type = "binomial",
                learners_outcome = "SL.glm", learners_trt = "SL.glm",
                folds = 5, weights = d$peso)
#t4 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat", baseline = covs,
#                shift = todos4, outcome_type = "binomial",
#                learners_outcome = "SL.glm", learners_trt = "SL.glm",
#                folds = 5, weights = d$peso)

ppd4_prev <- rbind(data.frame(cenario = "Observado",  tidy(obs)),
                   data.frame(cenario = "Sobe 1",     tidy(s1)),
                   data.frame(cenario = "Sobe 2",     tidy(s2)))
ppd4_dif <- lmtp_contrast(s1, s2, ref = obs, type = "additive")$estimates
ppd4_rp  <- lmtp_contrast(s1, s2, ref = obs, type = "rr")$estimates
ppd4_dif$cenario <- c("Sobe 1", "Sobe 2")
ppd4_rp$cenario  <- c("Sobe 1", "Sobe 2")
ppd4_prev; ppd4_dif; ppd4_rp


# =============================================================================
# ANÁLISE 4: CAL >= 4 mm (PIP) | idade_cat == 3 | peso wi_pesodel
# =============================================================================
d <- df %>%
  filter(idade_cat == 3, SES_adulto %in% c(1, 2)) %>%
  select(PIP, traj_2023, reg2, reg3, reg4, reg5, capital, ibge, peso) %>%
  na.omit() %>%
  as.data.frame()
nrow(d)

obs <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "PIP", baseline = covs,
                 shift = NULL, outcome_type = "binomial",
                 learners_outcome = "SL.glm", learners_trt = "SL.glm",
                 folds = 5, weights = d$peso)
s1 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "PIP", baseline = covs,
                shift = sobe1, outcome_type = "binomial",
                learners_outcome = "SL.glm", learners_trt = "SL.glm",
                folds = 5, weights = d$peso)
s2 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "PIP", baseline = covs,
                shift = sobe2, outcome_type = "binomial",
                learners_outcome = "SL.glm", learners_trt = "SL.glm",
                folds = 5, weights = d$peso)
#t4 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "PIP", baseline = covs,
#                shift = todos4, outcome_type = "binomial",
#                learners_outcome = "SL.glm", learners_trt = "SL.glm",
#                folds = 5, weights = d$peso)

cal3_prev <- rbind(data.frame(cenario = "Observado",  tidy(obs)),
                   data.frame(cenario = "Sobe 1",     tidy(s1)),
                   data.frame(cenario = "Sobe 2",     tidy(s2)))
cal3_dif <- lmtp_contrast(s1, s2, ref = obs, type = "additive")$estimates
cal3_rp  <- lmtp_contrast(s1, s2, ref = obs, type = "rr")$estimates
cal3_dif$cenario <- c("Sobe 1", "Sobe 2")
cal3_rp$cenario  <- c("Sobe 1", "Sobe 2")
cal3_prev; cal3_dif; cal3_rp


# =============================================================================
# ANÁLISE 5: CAL >= 4 mm (PIP) | idade_cat == 4 | peso wi_pesodel
# =============================================================================
d <- df %>%
  filter(idade_cat == 4, SES_adulto %in% c(1, 2)) %>%
  select(PIP, traj_2023, reg2, reg3, reg4, reg5, capital, ibge, peso) %>%
  na.omit() %>%
  as.data.frame()
nrow(d)

obs <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "PIP", baseline = covs,
                 shift = NULL, outcome_type = "binomial",
                 learners_outcome = "SL.glm", learners_trt = "SL.glm",
                 folds = 5, weights = d$peso)
s1 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "PIP", baseline = covs,
                shift = sobe1, outcome_type = "binomial",
                learners_outcome = "SL.glm", learners_trt = "SL.glm",
                folds = 5, weights = d$peso)
s2 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "PIP", baseline = covs,
                shift = sobe2, outcome_type = "binomial",
                learners_outcome = "SL.glm", learners_trt = "SL.glm",
                folds = 5, weights = d$peso)
#t4 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "PIP", baseline = covs,
#                shift = todos4, outcome_type = "binomial",
#                learners_outcome = "SL.glm", learners_trt = "SL.glm",
#                folds = 5, weights = d$peso)

cal4_prev <- rbind(data.frame(cenario = "Observado",  tidy(obs)),
                   data.frame(cenario = "Sobe 1",     tidy(s1)),
                   data.frame(cenario = "Sobe 2",     tidy(s2)))
cal4_dif <- lmtp_contrast(s1, s2, ref = obs, type = "additive")$estimates
cal4_rp  <- lmtp_contrast(s1, s2, ref = obs, type = "rr")$estimates
cal4_dif$cenario <- c("Sobe 1", "Sobe 2")
cal4_rp$cenario  <- c("Sobe 1", "Sobe 2")
cal4_prev; cal4_dif; cal4_rp


# =============================================================================
# ANÁLISE 6: Sangramento gengival | idade_cat == 1 | peso wi_pesodel
# =============================================================================
d <- df %>%
  filter(idade_cat == 1, SES_criança %in% c(1, 2)) %>%
  select(CPI_cat_adolescentes_Sang, traj_2023, reg2, reg3, reg4, reg5, capital, ibge, peso) %>%
  na.omit() %>%
  as.data.frame()
nrow(d)

obs <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat_adolescentes_Sang", baseline = covs,
                 shift = NULL, outcome_type = "binomial",
                 learners_outcome = "SL.glm", learners_trt = "SL.glm",
                 folds = 5, weights = d$peso)
s1 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat_adolescentes_Sang", baseline = covs,
                shift = sobe1, outcome_type = "binomial",
                learners_outcome = "SL.glm", learners_trt = "SL.glm",
                folds = 5, weights = d$peso)
s2 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat_adolescentes_Sang", baseline = covs,
                shift = sobe2, outcome_type = "binomial",
                learners_outcome = "SL.glm", learners_trt = "SL.glm",
                folds = 5, weights = d$peso)
#t4 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat_adolescentes_Sang", baseline = covs,
#                shift = todos4, outcome_type = "binomial",
#                learners_outcome = "SL.glm", learners_trt = "SL.glm",
#                folds = 5, weights = d$peso)

sang_prev <- rbind(data.frame(cenario = "Observado",  tidy(obs)),
                   data.frame(cenario = "Sobe 1",     tidy(s1)),
                   data.frame(cenario = "Sobe 2",     tidy(s2)))
sang_dif <- lmtp_contrast(s1, s2, ref = obs, type = "additive")$estimates
sang_rp  <- lmtp_contrast(s1, s2, ref = obs, type = "rr")$estimates
sang_dif$cenario <- c("Sobe 1", "Sobe 2")
sang_rp$cenario  <- c("Sobe 1", "Sobe 2")
sang_prev; sang_dif; sang_rp


# =============================================================================
# ANÁLISE 7: Cálculo | idade_cat == 1 | peso (como no seu Stata)
# =============================================================================
d <- df %>%
  filter(idade_cat == 1, SES_criança %in% c(1, 2)) %>%
  select(CPI_cat_adolescentes_Calc, traj_2023, reg2, reg3, reg4, reg5, capital, ibge, peso) %>%
  na.omit() %>%
  as.data.frame()
nrow(d)

obs <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat_adolescentes_Calc", baseline = covs,
                 shift = NULL, outcome_type = "binomial",
                 learners_outcome = "SL.glm", learners_trt = "SL.glm",
                 folds = 5, weights = d$peso)
s1 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat_adolescentes_Calc", baseline = covs,
                shift = sobe1, outcome_type = "binomial",
                learners_outcome = "SL.glm", learners_trt = "SL.glm",
                folds = 5, weights = d$peso)
s2 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat_adolescentes_Calc", baseline = covs,
                shift = sobe2, outcome_type = "binomial",
                learners_outcome = "SL.glm", learners_trt = "SL.glm",
                folds = 5, weights = d$peso)
#t4 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat_adolescentes_Calc", baseline = covs,
#                shift = todos4, outcome_type = "binomial",
#                learners_outcome = "SL.glm", learners_trt = "SL.glm",
#                folds = 5, weights = d$peso)

calc_prev <- rbind(data.frame(cenario = "Observado",  tidy(obs)),
                   data.frame(cenario = "Sobe 1",     tidy(s1)),
                   data.frame(cenario = "Sobe 2",     tidy(s2)))
calc_dif <- lmtp_contrast(s1, s2, ref = obs, type = "additive")$estimates
calc_rp  <- lmtp_contrast(s1, s2, ref = obs, type = "rr")$estimates
calc_dif$cenario <- c("Sobe 1", "Sobe 2")
calc_rp$cenario  <- c("Sobe 1", "Sobe 2")
calc_prev; calc_dif; calc_rp





##################### RICOS 4 e 5 quintil mais Ricos ###########################


# =============================================================================
# ANÁLISE 1: PPD >= 4 mm | idade_cat == 2 | peso wi_pesodel
# =============================================================================
d <- df %>%
  filter(idade_cat == 2, SES_criança %in% c(4, 5)) %>%
  select(CPI_cat, traj_2023, reg2, reg3, reg4, reg5, capital, ibge, peso) %>%
  na.omit() %>%
  as.data.frame()
nrow(d)

obs <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat", baseline = covs,
                 shift = NULL, outcome_type = "binomial",
                 learners_outcome = "SL.glm", learners_trt = "SL.glm",
                 folds = 5, weights = d$peso)
s1 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat", baseline = covs,
                shift = sobe1, outcome_type = "binomial",
                learners_outcome = "SL.glm", learners_trt = "SL.glm",
                folds = 5,  weights = d$peso)
s2 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat", baseline = covs,
                shift = sobe2, outcome_type = "binomial",
                learners_outcome = "SL.glm", learners_trt = "SL.glm",
                folds = 5, weights = d$peso)
#t4 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat", baseline = covs,
#                shift = todos4, outcome_type = "binomial",
#                learners_outcome = "SL.glm", learners_trt = "SL.glm",
#                folds = 5, weights = d$peso)

# Prevalência em cada cenário
ppd2_prev <- rbind(data.frame(cenario = "Observado",  tidy(obs)),
                   data.frame(cenario = "Sobe 1",     tidy(s1)),
                   data.frame(cenario = "Sobe 2",     tidy(s2)))
# Diferença de prevalência e razão de prevalência (comparado ao observado)
ppd2_dif <- lmtp_contrast(s1, s2, ref = obs, type = "additive")$estimates
ppd2_rp  <- lmtp_contrast(s1, s2, ref = obs, type = "rr")$estimates
ppd2_dif$cenario <- c("Sobe 1", "Sobe 2")
ppd2_rp$cenario  <- c("Sobe 1", "Sobe 2")
ppd2_prev; ppd2_dif; ppd2_rp


# =============================================================================
# ANÁLISE 2: PPD >= 4 mm | idade_cat == 3 | peso wi_pesodel
# =============================================================================
d <- df %>%
  filter(idade_cat == 3, SES_adulto %in% c(4, 5)) %>%
  select(CPI_cat, traj_2023, reg2, reg3, reg4, reg5, capital, ibge, peso) %>%
  na.omit() %>%
  as.data.frame()
nrow(d)

obs <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat", baseline = covs,
                 shift = NULL, outcome_type = "binomial",
                 learners_outcome = "SL.glm", learners_trt = "SL.glm",
                 folds = 5, weights = d$peso)
s1 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat", baseline = covs,
                shift = sobe1, outcome_type = "binomial",
                learners_outcome = "SL.glm", learners_trt = "SL.glm",
                folds = 5, weights = d$peso)
s2 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat", baseline = covs,
                shift = sobe2, outcome_type = "binomial",
                learners_outcome = "SL.glm", learners_trt = "SL.glm",
                folds = 5, weights = d$peso)
#t4 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat", baseline = covs,
#                shift = todos4, outcome_type = "binomial",
#                learners_outcome = "SL.glm", learners_trt = "SL.glm",
#                folds = 5, weights = d$peso)

ppd3_prev <- rbind(data.frame(cenario = "Observado",  tidy(obs)),
                   data.frame(cenario = "Sobe 1",     tidy(s1)),
                   data.frame(cenario = "Sobe 2",     tidy(s2)))
ppd3_dif <- lmtp_contrast(s1, s2, ref = obs, type = "additive")$estimates
ppd3_rp  <- lmtp_contrast(s1, s2, ref = obs, type = "rr")$estimates
ppd3_dif$cenario <- c("Sobe 1", "Sobe 2")
ppd3_rp$cenario  <- c("Sobe 1", "Sobe 2")
ppd3_prev; ppd3_dif; ppd3_rp


# =============================================================================
# ANÁLISE 3: PPD >= 4 mm | idade_cat == 4 | peso wi_pesodel
# =============================================================================
d <- df %>%
  filter(idade_cat == 4, SES_adulto %in% c(4, 5)) %>%
  select(CPI_cat, traj_2023, reg2, reg3, reg4, reg5, capital, ibge, peso) %>%
  na.omit() %>%
  as.data.frame()
nrow(d)

obs <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat", baseline = covs,
                 shift = NULL, outcome_type = "binomial",
                 learners_outcome = "SL.glm", learners_trt = "SL.glm",
                 folds = 5, weights = d$peso)
s1 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat", baseline = covs,
                shift = sobe1, outcome_type = "binomial",
                learners_outcome = "SL.glm", learners_trt = "SL.glm",
                folds = 5, weights = d$peso)
s2 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat", baseline = covs,
                shift = sobe2, outcome_type = "binomial",
                learners_outcome = "SL.glm", learners_trt = "SL.glm",
                folds = 5, weights = d$peso)
#t4 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat", baseline = covs,
#                shift = todos4, outcome_type = "binomial",
#                learners_outcome = "SL.glm", learners_trt = "SL.glm",
#                folds = 5, weights = d$peso)

ppd4_prev <- rbind(data.frame(cenario = "Observado",  tidy(obs)),
                   data.frame(cenario = "Sobe 1",     tidy(s1)),
                   data.frame(cenario = "Sobe 2",     tidy(s2)))
ppd4_dif <- lmtp_contrast(s1, s2, ref = obs, type = "additive")$estimates
ppd4_rp  <- lmtp_contrast(s1, s2, ref = obs, type = "rr")$estimates
ppd4_dif$cenario <- c("Sobe 1", "Sobe 2")
ppd4_rp$cenario  <- c("Sobe 1", "Sobe 2")
ppd4_prev; ppd4_dif; ppd4_rp


# =============================================================================
# ANÁLISE 4: CAL >= 4 mm (PIP) | idade_cat == 3 | peso wi_pesodel
# =============================================================================
d <- df %>%
  filter(idade_cat == 3, SES_adulto %in% c(4, 5)) %>%
  select(PIP, traj_2023, reg2, reg3, reg4, reg5, capital, ibge, peso) %>%
  na.omit() %>%
  as.data.frame()
nrow(d)

obs <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "PIP", baseline = covs,
                 shift = NULL, outcome_type = "binomial",
                 learners_outcome = "SL.glm", learners_trt = "SL.glm",
                 folds = 5, weights = d$peso)
s1 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "PIP", baseline = covs,
                shift = sobe1, outcome_type = "binomial",
                learners_outcome = "SL.glm", learners_trt = "SL.glm",
                folds = 5, weights = d$peso)
s2 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "PIP", baseline = covs,
                shift = sobe2, outcome_type = "binomial",
                learners_outcome = "SL.glm", learners_trt = "SL.glm",
                folds = 5, weights = d$peso)
#t4 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "PIP", baseline = covs,
#                shift = todos4, outcome_type = "binomial",
#                learners_outcome = "SL.glm", learners_trt = "SL.glm",
#                folds = 5, weights = d$peso)

cal3_prev <- rbind(data.frame(cenario = "Observado",  tidy(obs)),
                   data.frame(cenario = "Sobe 1",     tidy(s1)),
                   data.frame(cenario = "Sobe 2",     tidy(s2)))
cal3_dif <- lmtp_contrast(s1, s2, ref = obs, type = "additive")$estimates
cal3_rp  <- lmtp_contrast(s1, s2, ref = obs, type = "rr")$estimates
cal3_dif$cenario <- c("Sobe 1", "Sobe 2")
cal3_rp$cenario  <- c("Sobe 1", "Sobe 2")
cal3_prev; cal3_dif; cal3_rp


# =============================================================================
# ANÁLISE 5: CAL >= 4 mm (PIP) | idade_cat == 4 | peso wi_pesodel
# =============================================================================
d <- df %>%
  filter(idade_cat == 4, SES_adulto %in% c(4, 5)) %>%
  select(PIP, traj_2023, reg2, reg3, reg4, reg5, capital, ibge, peso) %>%
  na.omit() %>%
  as.data.frame()
nrow(d)

obs <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "PIP", baseline = covs,
                 shift = NULL, outcome_type = "binomial",
                 learners_outcome = "SL.glm", learners_trt = "SL.glm",
                 folds = 5, weights = d$peso)
s1 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "PIP", baseline = covs,
                shift = sobe1, outcome_type = "binomial",
                learners_outcome = "SL.glm", learners_trt = "SL.glm",
                folds = 5, weights = d$peso)
s2 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "PIP", baseline = covs,
                shift = sobe2, outcome_type = "binomial",
                learners_outcome = "SL.glm", learners_trt = "SL.glm",
                folds = 5, weights = d$peso)
#t4 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "PIP", baseline = covs,
#                shift = todos4, outcome_type = "binomial",
#                learners_outcome = "SL.glm", learners_trt = "SL.glm",
#                folds = 5, weights = d$peso)

cal4_prev <- rbind(data.frame(cenario = "Observado",  tidy(obs)),
                   data.frame(cenario = "Sobe 1",     tidy(s1)),
                   data.frame(cenario = "Sobe 2",     tidy(s2)))
cal4_dif <- lmtp_contrast(s1, s2, ref = obs, type = "additive")$estimates
cal4_rp  <- lmtp_contrast(s1, s2, ref = obs, type = "rr")$estimates
cal4_dif$cenario <- c("Sobe 1", "Sobe 2")
cal4_rp$cenario  <- c("Sobe 1", "Sobe 2")
cal4_prev; cal4_dif; cal4_rp


# =============================================================================
# ANÁLISE 6: Sangramento gengival | idade_cat == 1 | peso wi_pesodel
# =============================================================================
d <- df %>%
  filter(idade_cat == 1, SES_criança %in% c(4, 5)) %>%
  select(CPI_cat_adolescentes_Sang, traj_2023, reg2, reg3, reg4, reg5, capital, ibge, peso) %>%
  na.omit() %>%
  as.data.frame()
nrow(d)

obs <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat_adolescentes_Sang", baseline = covs,
                 shift = NULL, outcome_type = "binomial",
                 learners_outcome = "SL.glm", learners_trt = "SL.glm",
                 folds = 5, weights = d$peso)
s1 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat_adolescentes_Sang", baseline = covs,
                shift = sobe1, outcome_type = "binomial",
                learners_outcome = "SL.glm", learners_trt = "SL.glm",
                folds = 5, weights = d$peso)
s2 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat_adolescentes_Sang", baseline = covs,
                shift = sobe2, outcome_type = "binomial",
                learners_outcome = "SL.glm", learners_trt = "SL.glm",
                folds = 5, weights = d$peso)
#t4 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat_adolescentes_Sang", baseline = covs,
#                shift = todos4, outcome_type = "binomial",
#                learners_outcome = "SL.glm", learners_trt = "SL.glm",
#                folds = 5, weights = d$peso)

sang_prev <- rbind(data.frame(cenario = "Observado",  tidy(obs)),
                   data.frame(cenario = "Sobe 1",     tidy(s1)),
                   data.frame(cenario = "Sobe 2",     tidy(s2)))
sang_dif <- lmtp_contrast(s1, s2, ref = obs, type = "additive")$estimates
sang_rp  <- lmtp_contrast(s1, s2, ref = obs, type = "rr")$estimates
sang_dif$cenario <- c("Sobe 1", "Sobe 2")
sang_rp$cenario  <- c("Sobe 1", "Sobe 2")
sang_prev; sang_dif; sang_rp


# =============================================================================
# ANÁLISE 7: Cálculo | idade_cat == 1 | peso (como no seu Stata)
# =============================================================================
d <- df %>%
  filter(idade_cat == 1, SES_criança %in% c(4, 5)) %>%
  select(CPI_cat_adolescentes_Calc, traj_2023, reg2, reg3, reg4, reg5, capital, ibge, peso) %>%
  na.omit() %>%
  as.data.frame()
nrow(d)

obs <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat_adolescentes_Calc", baseline = covs,
                 shift = NULL, outcome_type = "binomial",
                 learners_outcome = "SL.glm", learners_trt = "SL.glm",
                 folds = 5, weights = d$peso)
s1 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat_adolescentes_Calc", baseline = covs,
                shift = sobe1, outcome_type = "binomial",
                learners_outcome = "SL.glm", learners_trt = "SL.glm",
                folds = 5, weights = d$peso)
s2 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat_adolescentes_Calc", baseline = covs,
                shift = sobe2, outcome_type = "binomial",
                learners_outcome = "SL.glm", learners_trt = "SL.glm",
                folds = 5, weights = d$peso)
#t4 <- lmtp_tmle(data = d, trt = "traj_2023", outcome = "CPI_cat_adolescentes_Calc", baseline = covs,
#                shift = todos4, outcome_type = "binomial",
#                learners_outcome = "SL.glm", learners_trt = "SL.glm",
#                folds = 5, weights = d$peso)

calc_prev <- rbind(data.frame(cenario = "Observado",  tidy(obs)),
                   data.frame(cenario = "Sobe 1",     tidy(s1)),
                   data.frame(cenario = "Sobe 2",     tidy(s2)))
calc_dif <- lmtp_contrast(s1, s2, ref = obs, type = "additive")$estimates
calc_rp  <- lmtp_contrast(s1, s2, ref = obs, type = "rr")$estimates
calc_dif$cenario <- c("Sobe 1", "Sobe 2")
calc_rp$cenario  <- c("Sobe 1", "Sobe 2")
calc_prev; calc_dif; calc_rp























