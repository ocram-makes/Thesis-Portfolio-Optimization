# PACCHETTI UTILIZZATI

library(readxl)
library(gridExtra)
library(grid)
library(HierPortfolios)
library(quadprog)
library(riskParityPortfolio)


# Creazione cartella di output se non esiste
if (!dir.exists("grafici analisi")) {
  dir.create("grafici analisi")
}

#per importare il dataset:
#  dati_semplici <- read_excel("dati_backtest.xlsx")

# PREPARAZIONE DATI E SOSTITUZIONE CON TICKER UFFICIALI

# 1. Selezione dei titoli con i nomi del tuo Excel
nomi_excel <- c("LVMH", "TKY", "KO", "JJ", "BAC", "EXX", "SP", "SMALL", "EMM", 
                "COEU", "BSET", "BCEU", "TIPEU", "INFR", "ORO", "COMM", "BTC")

rendimenti <- dati_semplici[, nomi_excel]
rendimenti_puliti <- na.omit(rendimenti)

# 2. Vettore con i Ticker Ufficiali (nello stesso identico ordine)
ticker_ufficiali <- c("MC.PA", "TKY", "KO", "JNJ", "BAC", "XOM", "CSSPX.MI", 
                      "IUSN.DE", "EIMI.MI", "IMEU.MI", "BTMA.AS", "IEAC.MI", 
                      "IBCI.MI", "IQQI.DE", "SGLD.MI", "PCOM.DE", "BTCE.DE")

# 3. Rinominare le colonne PRIMA di calcolare la covarianza. 
colnames(rendimenti_puliti) <- ticker_ufficiali

# Calcolo Matrice
matrice_covarianza <- cov(rendimenti_puliti)
N <- ncol(matrice_covarianza)
nomi_titoli <- colnames(matrice_covarianza)



# 1. GLOBAL MINIMUM VARIANCE (GMV)

Dmat <- 2 * matrice_covarianza 
dvec <- rep(0, N)              
Amat <- cbind(rep(1, N), diag(N)) 
bvec <- c(1, rep(0, N))

soluzione_gmv <- solve.QP(Dmat, dvec, Amat, bvec, meq = 1)
pesi_GMV_perc <- round(soluzione_gmv$solution * 100, 2)

names(pesi_GMV_perc) <- nomi_titoli



# 2. TRADITIONAL RISK PARITY (ERC)

modello_ERC <- riskParityPortfolio(Sigma = matrice_covarianza)
pesi_ERC_perc <- round(modello_ERC$w * 100, 2)

names(pesi_ERC_perc) <- nomi_titoli



# 3. HIERARCHICAL EQUAL RISK CONTRIBUTION (HERC)

set.seed(123) 

modello_HERC <- HERC_Portfolio(matrice_covarianza, 
                               linkage = "ward", 
                               graph = TRUE, 
                               clusters = NULL)

pesi_HERC_raw <- modello_HERC[[1]][["weights"]]
pesi_HERC_perc <- round(as.numeric(pesi_HERC_raw) * 100, 2)
names(pesi_HERC_perc) <- nomi_titoli


# 4. HIERARCHICAL RISK PARITY (HRP)

pesi_Hier <- HRP_Portfolio(matrice_covarianza, graph = TRUE)

# pesi_Hier è un data.frame. Estraiamo la prima colonna per avere un vettore
pesi_HRP_raw <- pesi_Hier[, 1]
pesi_HRP_perc <- round(pesi_HRP_raw * 100, 2)

# Associamo i nomi corretti prendendoli dalle righe del data.frame (rownames)
names(pesi_HRP_perc) <- rownames(pesi_Hier)



# 5. CREAZIONE TABELLA UNICA COMPARATIVA ED ESPORTAZIONE

tabella_comparativa <- data.frame(
  Asset = nomi_titoli,
  "GMV (%)"  = pesi_GMV_perc[nomi_titoli],
  "ERC (%)"  = pesi_ERC_perc[nomi_titoli],
  "HRP (%)"  = pesi_HRP_perc[nomi_titoli],
  "HERC (%)" = pesi_HERC_perc[nomi_titoli],
  row.names  = NULL,
  check.names = FALSE
)

# ESPORTAZIONE IN PNG 
png("grafici analisi/Tabella_Comparativa_Strategie.png", width = 800, height = 800, res = 130)
grid.newpage()
tema_tabella <- ttheme_default(
  core = list(fg_params=list(cex=0.95)),
  colhead = list(fg_params=list(cex=1, fontface="bold"))
)
grid.table(tabella_comparativa, rows = NULL, theme = tema_tabella)
dev.off()