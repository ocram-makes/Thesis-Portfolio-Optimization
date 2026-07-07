# PACCHETTI UTILIZZATI

library(PerformanceAnalytics)
library(gridExtra)
library(grid)
library(xts)
library(ggplot2)
library(scales)
library(patchwork)
library(corrplot)
library(readxl)

#per importare il dataset:
#dati <- read_excel("C:/Users/Marco/Desktop/TESI/dati_tesi.xlsx", sheet = "rendimenti lineari")

# CREAZIONE CARTELLA DI SALVATAGGIO
nome_cartella <- "grafici analisi"
if (!dir.exists(nome_cartella)) {
  dir.create(nome_cartella)
}

# FUNZIONI
calc_geo <- function(x) { prod(1 + x)^(1 / length(x)) - 1 }
calc_cv <- function(x) { sd(x) / abs(mean(x)) }

# PREPARAZIONE DATI

nomi_excel <- c("LVMH", "TKY", "KO", "JJ", "BAC", "EXX", "SP", "SMALL", 
                "EMM", "COEU", "BSET", "BCEU", "TIPEU", "INFR", "ORO", "COMM", "BTC")

ticker_ufficiali <- c("MC.PA", "TKY", "KO", "JNJ", "BAC", "XOM", "CSSPX.MI", 
                      "IUSN.DE", "EIMI.MI", "IMEU.MI", "BTMA.AS", "IEAC.MI", 
                      "IBCI.MI", "IQQI.DE", "SGLD.MI", "PCOM.DE", "BTCE.DE")

# SOSTITUZIONE NOMI DELLE COLONNE
# previene errori se ci sono discrepanze con Excel
for (i in 1:length(nomi_excel)) {
  posizione <- which(trimws(colnames(dati)) == trimws(nomi_excel[i]))
  if (length(posizione) > 0) {
    colnames(dati)[posizione] <- ticker_ufficiali[i]
  } else {
    warning(paste("Attenzione: La colonna '", nomi_excel[i], "' non trovata nel file Excel.", sep=""))
  }
}

# CREAZIONE CATEGORIE
dati$"Azioni growth"  <- rowMeans(dati[, c("MC.PA", "TKY")])
dati$"Azioni value"   <- rowMeans(dati[, c("KO", "JNJ", "BAC", "XOM")])
dati$"ETF azionari"   <- rowMeans(dati[, c("CSSPX.MI", "IUSN.DE", "EIMI.MI", "IMEU.MI")])
dati$"Obbligazioni"   <- rowMeans(dati[, c("IEAC.MI", "IBCI.MI", "BTMA.AS")])
dati$"Materie prime"  <- rowMeans(dati[, c("PCOM.DE", "SGLD.MI")])
dati$"Infrastrutture" <- dati$"IQQI.DE"
dati$"Criptovalute"   <- dati$"BTCE.DE"

nomi_categorie <- c("Azioni growth", "Azioni value", "ETF azionari", 
                    "Obbligazioni", "Materie prime", "Infrastrutture", "Criptovalute")


# PARTE A: SINGOLI ASSET

tab_pos_asset <- data.frame(
  Ticker = ticker_ufficiali,
  "Media (%)" = round(apply(dati[, ticker_ufficiali], 2, mean) * 100, 2),
  "Mediana (%)" = round(apply(dati[, ticker_ufficiali], 2, median) * 100, 2),
  "CAGR (%)" = round(apply(dati[, ticker_ufficiali], 2, calc_geo) * 100, 2),
  check.names = FALSE
)

tab_var_asset <- data.frame(
  Ticker = ticker_ufficiali,
  "σ²" = round(apply(dati[, ticker_ufficiali], 2, var) * 10000, 2),
  "σ (%)" = round(apply(dati[, ticker_ufficiali], 2, sd) * 100, 2),
  "IQR (%)" = round(apply(dati[, ticker_ufficiali], 2, IQR) * 100, 2),
  "CV" = round(apply(dati[, ticker_ufficiali], 2, calc_cv), 2),
  check.names = FALSE
)

tab_forma_asset <- data.frame(
  Ticker = ticker_ufficiali,
  "Skewness" = round(apply(dati[, ticker_ufficiali], 2, PerformanceAnalytics::skewness, method = "sample"), 2),
  "Curtosi Eccesso" = round(apply(dati[, ticker_ufficiali], 2, PerformanceAnalytics::kurtosis, method = "sample"), 2),
  check.names = FALSE
)

png("grafici analisi/Asset_Tab_Posizione.png", width = 650, height = 700, res = 130); grid.newpage(); grid.table(tab_pos_asset, rows = NULL); dev.off()
png("grafici analisi/Asset_Tab_Variabilita.png", width = 850, height = 700, res = 130); grid.newpage(); grid.table(tab_var_asset, rows = NULL); dev.off()
png("grafici analisi/Asset_Tab_Forma.png", width = 600, height = 700, res = 130); grid.newpage(); grid.table(tab_forma_asset, rows = NULL); dev.off()

png("grafici analisi/Asset_Istogrammi.png", width = 1600, height = 1200, res = 150); par(mfrow = c(4, 5), mar = c(3, 3, 3, 1)); for(i in ticker_ufficiali) { hist(dati[[i]], main = i, xlab = "", ylab = "", col = "steelblue", border = "white") }; dev.off()
png("grafici analisi/Asset_Boxplot.png", width = 1600, height = 1200, res = 150); par(mfrow = c(4, 5), mar = c(3, 3, 3, 1)); for(i in ticker_ufficiali) { boxplot(dati[[i]], main = i, col = "lightgray", outcol = "red", pch = 20) }; dev.off()
png("grafici analisi/Asset_QQNorm.png", width = 1600, height = 1200, res = 150); par(mfrow = c(4, 5), mar = c(3, 3, 3, 1)); for(i in ticker_ufficiali) { qqnorm(dati[[i]], main = i, xlab = "", ylab = "", col = "darkred"); qqline(dati[[i]], col="black") }; dev.off()



# PARTE B: CATEGORIE

tab_pos_cat <- data.frame(
  "Classe di Asset" = nomi_categorie,
  "Media (%)" = round(apply(dati[, nomi_categorie], 2, mean) * 100, 2),
  "Mediana (%)" = round(apply(dati[, nomi_categorie], 2, median) * 100, 2),
  "CAGR (%)" = round(apply(dati[, nomi_categorie], 2, calc_geo) * 100, 2),
  check.names = FALSE
)

tab_var_cat <- data.frame(
  "Classe di Asset" = nomi_categorie,
  "σ²" = round(apply(dati[, nomi_categorie], 2, var) * 10000, 2),
  "σ (%)" = round(apply(dati[, nomi_categorie], 2, sd) * 100, 2),
  "IQR (%)" = round(apply(dati[, nomi_categorie], 2, IQR) * 100, 2),
  "CV" = round(apply(dati[, nomi_categorie], 2, calc_cv), 2),
  check.names = FALSE
)

tab_forma_cat <- data.frame(
  "Classe di Asset" = nomi_categorie,
  "Skewness" = round(apply(dati[, nomi_categorie], 2, PerformanceAnalytics::skewness, method = "sample"), 2),
  "Curtosi Eccesso" = round(apply(dati[, nomi_categorie], 2, PerformanceAnalytics::kurtosis, method = "sample"), 2),
  check.names = FALSE
)

png("grafici analisi/Cat_Tab_Posizione.png", width = 800, height = 350, res = 130); grid.newpage(); grid.table(tab_pos_cat, rows = NULL); dev.off()
png("grafici analisi/Cat_Tab_Variabilita.png", width = 1000, height = 350, res = 130); grid.newpage(); grid.table(tab_var_cat, rows = NULL); dev.off()
png("grafici analisi/Cat_Tab_Forma.png", width = 650, height = 350, res = 130); grid.newpage(); grid.table(tab_forma_cat, rows = NULL); dev.off()

png("grafici analisi/Cat_Boxplot.png", width = 1400, height = 900, res = 150); par(mfrow = c(3, 3), mar = c(3, 3, 3, 1)); for(i in nomi_categorie) { boxplot(dati[[i]], main = i, col = "lightgray", outcol = "red", pch = 20) }; dev.off()
png("grafici analisi/Cat_QQNorm.png", width = 1400, height = 900, res = 150); par(mfrow = c(3, 3), mar = c(3, 3, 3, 1)); for(i in nomi_categorie) { qqnorm(dati[[i]], main = i, xlab = "", ylab = "", col = "darkorange"); qqline(dati[[i]], col="black") }; dev.off()



# PARTE C: ANALISI TEMPORALE E GRAFICI ROLLING

rendimenti_categorie <- dati[, nomi_categorie]
date_serie <- as.Date(dati[[1]]) 
serie_storica_cat <- xts(rendimenti_categorie, order.by = date_serie)

finestra_rolling <- 12 

png("grafici analisi/Analisi_Rolling_Mensile.png", width = 1800, height = 1100, res = 150)
par(mfrow = c(2, 2), mar = c(6, 5, 2, 2), cex.axis = 0.9)


# 1. Volatilità Rolling 
vol_rolling <- rollapply(serie_storica_cat[, c("Criptovalute", "Azioni growth", "Obbligazioni")], 
                         width = finestra_rolling, FUN = sd.annualized, scale = 12, by.column = TRUE, align = "right")
vol_rolling_clean <- na.omit(vol_rolling)

chart.TimeSeries(vol_rolling_clean, main = "", xaxis = FALSE, colorset = c("orange", "purple", "black"), lwd = 2, legend.loc = "topleft")
axis.Date(1, at = seq(min(index(vol_rolling_clean)), max(index(vol_rolling_clean)), by = "3 months"), format = "%b %y", las = 2)


# 2. Correlazione Rolling: Azioni vs Obbligazioni
corr_obb <- rollapply(serie_storica_cat[, c("Obbligazioni", "ETF azionari")], 
                      width = finestra_rolling, FUN = function(x) cor(x[,1], x[,2]), by.column = FALSE, align = "right")
corr_obb_clean <- na.omit(corr_obb)
colnames(corr_obb_clean) <- "Correlazione"

chart.TimeSeries(corr_obb_clean, main = "", xaxis = FALSE, colorset = "darkred", lwd = 2, ylim = c(-1, 1))
axis.Date(1, at = seq(min(index(corr_obb_clean)), max(index(corr_obb_clean)), by = "3 months"), format = "%b %y", las = 2)


# 3. Correlazione Rolling: Azioni vs Materie prime
corr_real <- rollapply(serie_storica_cat[, c("Materie prime", "ETF azionari")], 
                       width = finestra_rolling, FUN = function(x) cor(x[,1], x[,2]), by.column = FALSE, align = "right")
corr_real_clean <- na.omit(corr_real)
colnames(corr_real_clean) <- "Correlazione"

chart.TimeSeries(corr_real_clean, main = "", xaxis = FALSE, colorset = "darkgreen", lwd = 2, ylim = c(-1, 1))
axis.Date(1, at = seq(min(index(corr_real_clean)), max(index(corr_real_clean)), by = "3 months"), format = "%b %y", las = 2)

dev.off()


# HEATMAP
crea_heatmap_mensile <- function(nome_cat, globale_xts) {
  df_heatmap <- data.frame(Data = index(globale_xts), Rendimento = as.numeric(globale_xts[, nome_cat]))
  df_heatmap$Anno <- as.factor(format(df_heatmap$Data, "%Y"))
  df_heatmap$Mese_num <- as.numeric(format(df_heatmap$Data, "%m"))
  nomi_mesi <- c("Gen", "Feb", "Mar", "Apr", "Mag", "Giu", "Lug", "Ago", "Set", "Ott", "Nov", "Dic")
  df_heatmap$Mese <- factor(nomi_mesi[df_heatmap$Mese_num], levels = nomi_mesi)
  
  ggplot(df_heatmap, aes(x = Mese, y = Anno, fill = Rendimento)) +
    geom_tile(color = "white", linewidth = 0.5) +
    geom_text(aes(label = percent(Rendimento, accuracy = 0.1)), color = "black", size = 3.5) +
    scale_fill_gradient2(low = "#B2182B", mid = "#F7F7F7", high = "#2166AC", midpoint = 0, labels = percent_format()) +
    theme_minimal() + labs(title = nome_cat, x = "", y = "") +
    theme(legend.position = "none", axis.text.x = element_text(angle = 45, hjust = 1, size = 9), axis.text.y = element_text(size = 9), plot.title = element_text(face = "bold", size = 12))
}

griglia_heatmap <- (crea_heatmap_mensile("Azioni growth", serie_storica_cat) | crea_heatmap_mensile("Azioni value", serie_storica_cat)) / 
  (crea_heatmap_mensile("Obbligazioni", serie_storica_cat) | crea_heatmap_mensile("Materie prime", serie_storica_cat)) + 
  plot_annotation(title = 'Mappe di Calore dei Rendimenti Mensili Storici per Classe di Asset', theme = theme(plot.title = element_text(size = 18, face = "bold", hjust = 0.5)))

ggsave("grafici analisi/Heatmap_Mensili_2x2.png", plot = griglia_heatmap, width = 14, height = 10, dpi = 300)


# ISTOGRAMMI DI DENSITA' PER CATEGORIE
png("grafici analisi/Cat_Densita_All.png", width = 1600, height = 800, res = 150)
par(mfrow = c(2, 4), mar = c(5, 5, 4, 1)) 
for (categoria in nomi_categorie) {
  dati_singoli <- as.numeric(serie_storica_cat[, categoria])
  hist(dati_singoli, main = categoria, xlab = "Rendimenti", ylab = "Densità", col = "lightgray", border = "white", breaks = 20, prob = TRUE)
  lines(density(dati_singoli), col = "darkblue", lwd = 2)
  abline(v = 0, col = "red", lty = 2, lwd = 1.5)
}
dev.off()


# PARTE D: MATRICI DI CORRELAZIONE

palette_prof <- colorRampPalette(c("#2166AC", "#FFFFFF", "#B2182B"))(200)

cor_titoli <- cor(dati[, ticker_ufficiali])
png("grafici analisi/Matrice_Correlazione_Asset.png", width = 1400, height = 1400, res = 150)
corrplot(cor_titoli, method = "color", type = "upper", diag = FALSE, order = "hclust", 
         addCoef.col = "black", number.cex = 0.75, tl.col = "black", tl.srt = 45, col = palette_prof,
         mar = c(0,0,2,0), main = "Matrice di Correlazione tra i Singoli Asset (Ticker)")
dev.off()

cor_categorie <- cor(rendimenti_categorie)
png("grafici analisi/Matrice_Correlazione_Categorie.png", width = 1200, height = 1200, res = 150)
corrplot(cor_categorie, method = "color", type = "lower", diag = FALSE, order = "hclust", 
         addCoef.col = "black", number.cex = 0.9, tl.col = "black", tl.srt = 45, tl.cex = 1, col = palette_prof,
         mar = c(0,0,2,0), main = "Matrice di Correlazione per Macro Classi di Asset")
dev.off()

par(mfrow = c(1, 1))
