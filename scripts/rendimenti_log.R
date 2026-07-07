# PACCHETTI UTILIZZATI

library(readxl)
library(ggplot2)
library(tidyr)
library(dplyr)
library(scales)
library(xts)

#per importare il dataset:
#dati <- read_excel("dati_tesi.xlsx", sheet = "rendimenti log")


# 1. GRAFICO A GRIGLIA (17 ASSET) DA RENDIMENTI LOGARITMICI

date_serie <- as.Date(dati_tesi[[1]], format = "%d/%m/%Y")

nomi_asset <- c("LVMH", "TKY", "JJ", "KO", "BAC", "EXX", 
                "SP", "SMALL", "EMM", "COEU", "BSET", 
                "BCEU", "TIPEU", "INFR", "ORO", "COMM", "BTC")

rendimenti_log <- dati_tesi[, nomi_asset]

rendimenti_log_xts <- xts(rendimenti_log, order.by = date_serie)

# Calcolo Matematico dei Rendimenti Cumulati (da Log a Percentuali)
# si utilizza apply per fare la somma cumulativa (cumsum) lungo il tempo
rendimenti_log_cumulati <- apply(rendimenti_log_xts, 2, cumsum)

# Trasformazione somma logaritmica in rendimento percentuale reale
rendimenti_cumulati_pct <- exp(rendimenti_log_cumulati) - 1

# Ricostruzione oggetto serie storica
rendimenti_cumulati_xts <- xts(rendimenti_cumulati_pct, order.by = index(rendimenti_log_xts))

# Preparazione dei dati per ggplot2 (Wide to Long)
df_plot <- data.frame(Data = index(rendimenti_cumulati_xts), coredata(rendimenti_cumulati_xts))

df_long <- pivot_longer(df_plot, 
                        cols = -Data, 
                        names_to = "Asset", 
                        values_to = "Rendimento_Cumulato")

df_long$Asset <- factor(df_long$Asset, levels = nomi_asset)

# Creazione del Grafico Accademico a Griglia
grafico_cumulati <- ggplot(df_long, aes(x = Data, y = Rendimento_Cumulato, color = Asset)) +
  geom_line(linewidth = 0.8) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "black", linewidth = 0.5) +
  
  # Crea 17 grafici separati. Con ncol = 4 l'ultima riga ospiterà l'asset extra
  facet_wrap(~ Asset, scales = "free_y", ncol = 4) + 
  
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  theme_minimal() +
  theme(
    legend.position = "none",
    strip.text = element_text(face = "bold", size = 10, color = "black"),
    strip.background = element_rect(fill = "lightgray", color = NA),
    axis.text.x = element_text(angle = 45, hjust = 1, size = 8),
    axis.text.y = element_text(size = 8),
    plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
    plot.subtitle = element_text(size = 11, hjust = 0.5, color = "darkgray"),
    panel.spacing = unit(1, "lines")
  ) +
  labs(
    title = "Rendimenti Cumulati Individuali (Aprile 2022 - Oggi)",
    subtitle = "Elaborazione da rendimenti logaritmici mensili",
    x = "Data",
    y = "Rendimento Cumulato (%)"
  )

print(grafico_cumulati)


# 2. GRAFICI CUMULATI INDIVIDUALI - ESECUZIONE MANUALE E CONTROLLATA

library(xts)
library(PerformanceAnalytics)

# PREPARAZIONE DELLA SERIE STORICA
date_serie <- as.Date(dati_tesi[[1]], format = "%d/%m/%Y") 
nomi_asset <- c("LVMH", "TKY", "JJ", "KO", "BAC", "EXX", 
                "SP", "SMALL", "EMM", "COEU", "BSET", 
                "BCEU", "TIPEU", "INFR", "ORO", "COMM", "BTC")

dati_selezionati <- dati_tesi[, nomi_asset]
serie_storica_log <- xts(dati_selezionati, order.by = date_serie)

serie_storica_semplici <- exp(serie_storica_log) - 1


# -- AZIONI VALUE & GROWTH --
chart.CumReturns(serie_storica_semplici[, "LVMH"], main = "Rendimento Cumulato: LVMH", ylab = "Rendimento Cumulato", xlab = "Data", colorset = "#1f77b4", lwd = 2)

chart.CumReturns(serie_storica_semplici[, "TKY"], main = "Rendimento Cumulato: TKY", ylab = "Rendimento Cumulato", xlab = "Data", colorset = "#1f77b4", lwd = 2)

chart.CumReturns(serie_storica_semplici[, "JJ"], main = "Rendimento Cumulato: JNJ", ylab = "Rendimento Cumulato", xlab = "Data", colorset = "#1f77b4", lwd = 2)

chart.CumReturns(serie_storica_semplici[, "KO"], main = "Rendimento Cumulato: Coca-Cola", ylab = "Rendimento Cumulato", xlab = "Data", colorset = "#1f77b4", lwd = 2)

chart.CumReturns(serie_storica_semplici[, "BAC"], main = "Rendimento Cumulato: BAC", ylab = "Rendimento Cumulato", xlab = "Data", colorset = "#1f77b4", lwd = 2)

chart.CumReturns(serie_storica_semplici[, "EXX"], main = "Rendimento Cumulato: EXX", ylab = "Rendimento Cumulato", xlab = "Data", colorset = "#1f77b4", lwd = 2)

# -- ETF AZIONARI --
chart.CumReturns(serie_storica_semplici[, "SP"], main = "Rendimento Cumulato: S&P 500", ylab = "Rendimento Cumulato", xlab = "Data", colorset = "#1f77b4", lwd = 2)

chart.CumReturns(serie_storica_semplici[, "SMALL"], main = "Rendimento Cumulato: Small Cap Globale", ylab = "Rendimento Cumulato", xlab = "Data", colorset = "#1f77b4", lwd = 2)

chart.CumReturns(serie_storica_semplici[, "EMM"], main = "Rendimento Cumulato: Mercati Emergenti", ylab = "Rendimento Cumulato", xlab = "Data", colorset = "#1f77b4", lwd = 2)

chart.CumReturns(serie_storica_semplici[, "COEU"], main = "Rendimento Cumulato: Europa (Core)", ylab = "Rendimento Cumulato", xlab = "Data", colorset = "#1f77b4", lwd = 2)

# -- OBBLIGAZIONARIO E TASSI --
chart.CumReturns(serie_storica_semplici[, "BSET"], main = "Rendimento Cumulato: T-Bills 0-1 Anno", ylab = "Rendimento Cumulato", xlab = "Data", colorset = "#1f77b4", lwd = 2)

chart.CumReturns(serie_storica_semplici[, "BCEU"], main = "Rendimento Cumulato: Corporate Bond EU", ylab = "Rendimento Cumulato", xlab = "Data", colorset = "#1f77b4", lwd = 2)

chart.CumReturns(serie_storica_semplici[, "TIPEU"], main = "Rendimento Cumulato: Inflation-Linked EU", ylab = "Rendimento Cumulato", xlab = "Data", colorset = "#1f77b4", lwd = 2)

# -- ALTERNATIVI E REAL ASSETS --
chart.CumReturns(serie_storica_semplici[, "INFR"], main = "Rendimento Cumulato: Infrastrutture", ylab = "Rendimento Cumulato", xlab = "Data", colorset = "#1f77b4", lwd = 2)

chart.CumReturns(serie_storica_semplici[, "ORO"], main = "Rendimento Cumulato: Oro Fisico", ylab = "Rendimento Cumulato", xlab = "Data", colorset = "#1f77b4", lwd = 2)

chart.CumReturns(serie_storica_semplici[, "COMM"], main = "Rendimento Cumulato: Materie Prime", ylab = "Rendimento Cumulato", xlab = "Data", colorset = "#1f77b4", lwd = 2)

chart.CumReturns(serie_storica_semplici[, "BTC"], main = "Rendimento Cumulato: Bitcoin", ylab = "Rendimento Cumulato", xlab = "Data", colorset = "#1f77b4", lwd = 2)