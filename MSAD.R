#Criando a massa salarial disponivel
# Pacotes
library(dplyr)
library(lubridate)
library(readxl)
library(lubridate)
library(urca)
library(vars)
library(boot)
library(ggplot2)
#####Criar base de massa salarial disponivel ##### 
# --- 1) PNAD Contínua (mar/2012 em diante) ---
# Suponha um data.frame pnadc com colunas: date (Date), PO (pessoas), RM (R$ correntes, rendimento efetivo)
# Ex.: pnadc <- read.csv("pnadc_po_rm_efetivo.csv")  # (você trará do SIDRA ou do seu pipeline)
pnadc <- read_excel("C:/Users/m-hen/OneDrive/Área de Trabalho/pnadc.xlsx")
pnadc <- pnadc %>%
  mutate(MRB = po * rm)

#2)BPS (benefícios de proteção social): BPS = BPC + BolsaFamilia + SeguroDesemprego + AbonoSalarial

beneficios <- read_excel("C:/Users/m-hen/OneDrive/Área de Trabalho/bps.xlsx")
beneficios <- beneficios %>%
  mutate(
    BPS = assistencia_social + seguro_desemprego + previdencia
  )

# Verifique se os data.frames têm a mesma quantidade de linhas
nrow(pnadc)
nrow(beneficios)

# Se estiverem alinhados corretamente:
massa_salarial <- pnadc$MRB + beneficios$BPS
msa <- data.frame(massa_salarial = massa_salarial)


# 1) Calcular a fração tributada (tau) com base nos dados do BCB
MSAD_BCB <- read_excel("C:/Users/m-hen/OneDrive/Área de Trabalho/MSAD_BCB.xlsx")
MSA_BCB <- read_excel("C:/Users/m-hen/OneDrive/Área de Trabalho/MSA_BCB.xlsx")
bcb <- data.frame(tau = 1 - (MSAD_BCB$msad_bcb / MSA_BCB$msa_bcb))
nrow(bcb)

#2) juntar a coluna tau do data frame bcb como uma coluna no data frame msa
msa <- msa %>% mutate(tau = bcb$tau)


# 3) Calcular a tributação e a MSAD
msad <- msa %>%
  mutate(
    trib_total = tau * massa_salarial,   # (IR + CP)
    MSAD = massa_salarial - trib_total   # Massa Salarial Ampliada Disponível
  )
  

#deflacionar a MSAD
ipca <- read_excel("C:/Users/m-hen/OneDrive/Área de Trabalho/ipca.xlsx")
base_ipca <- ipca %>% filter(data == as.Date("2023-12-01")) %>% pull(ipca)
ipca <- ipca %>%
  mutate(ipca = ipca / base_ipca * 100)
#Juntar com a MSAD
msad$MSAD_real <- msad$MSAD / (ipca$ipca[1:nrow(msad)] / 100)
msad_real <- msad


#####Teste de Cointegração#####
msad_real <- read_excel("C:/Users/m-hen/OneDrive/Área de Trabalho/msad_real.xlsx")
# Remover as 6 primeiras colunas
ts_data <- as.matrix(msad_real[, -c(1:5)])

johansen_stat <- function(data, indices) {
  # Reamostragem já é feita pelo tsboot, então usamos os dados inteiros
  test <- ca.jo(data, type="trace", ecdet="const", K=2)
  return(test@teststat)  # retorna estatística de teste de traço
}

# ts_data: sua matriz de séries temporais (apenas valores, sem datas)
#set.seed(123)

# Block bootstrap com blocos de tamanho 4
#boot_result <- tsboot(ts_data_scaled , statistic=johansen_stat,
 #                     R = 1000,  # número de replicações
  #                    l = 4,      # tamanho do bloco
   #                   sim = "fixed")  # block bootstrap

cor(ts_data)
apply(ts_data, 2, var)

# Padronizar as séries (média = 0, sd = 1)
ts_data_scaled <- scale(ts_data)

# Ajustar VAR com número máximo de lags, por exemplo 8. Isso serve para escolher o numero de K
var_select <- VARselect(ts_data_scaled, lag.max = 8, type = "const")

# Visualizar critérios
var_select$selection

# Teste de Johansen
johansen_test <- ca.jo(ts_data_scaled, type = "trace", ecdet = "const", K = 2)

# Resumo do teste
summary(johansen_test)

# Vetores de cointegração (beta)
beta <- johansen_test@V
beta

# Pesos de ajuste (alfa)
alpha <- johansen_test@W
alpha

# Estimar o VECM (ECM) com r=1 vetor de cointegração
vecm_model <- cajorls(johansen_test, r = 1)

# Resumo do modelo ECM
summary(vecm_model$rlm)

#####Opcional#####
# Converter VECM em VAR (em níveis)
vecm_var <- vec2var(johansen_test, r = 1)

# Exemplo: função impulso-resposta
irf_res <- irf(vecm_var, impulse = "MSAD_real", response = "consumo", n.ahead = 24)
plot(irf_res)

# Extrair dados da IRF
irf_df <- data.frame(
  horizonte = 0:24,
  resposta  = irf_res$irf$MSAD_real[, "consumo"],
  lower     = irf_res$Lower$MSAD_real[, "consumo"],
  upper     = irf_res$Upper$MSAD_real[, "consumo"]
)

# Gráfico com ggplot2
ggplot(irf_df, aes(x = horizonte, y = resposta)) +
  geom_line(color = "blue", size = 1) +
  geom_ribbon(aes(ymin = lower, ymax = upper), fill = "blue", alpha = 0.2) +
  labs(
    title = "Função Impulso-Resposta (IRF)",
    subtitle = "Impulso: MSAD_real → Resposta: Consumo",
    x = "Horizonte (períodos)",
    y = "Resposta"
  ) +
  theme_minimal(base_size = 14)
