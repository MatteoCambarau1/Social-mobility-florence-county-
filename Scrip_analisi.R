####punto 4

# 1. INSTALLAZIONE E CARICAMENTO LIBRERIE
# Decommenta la riga sotto se non hai mai installato dplyr
#install.packages("dplyr") 

library(dplyr)

# 2. CARICAMENTO DATI
# Il tuo file "atlas_for R.csv" usa il tabulatore (\t) come separatore
data <- read.table("atlas_for R.csv", header = TRUE, sep = "\t", fill = TRUE)

# 3. IMPOSTAZIONE PARAMETRI (Florence, SC - Tract 45041001000)
my_state  <- 45
my_county <- 41
my_tract  <- 1000  # Il tract 001000 nel dataset è memorizzato come 1000

# --- ESTRAZIONE E CALCOLI ---

# A. Valore specifico per il tuo Census Tract
tract_val <- data %>%
  filter(state == my_state, county == my_county, tract == my_tract) %>%
  select(kfr_pooled_p25) %>%
  pull()

# B. Media ponderata dello STATO (South Carolina)
state_avg <- data %>%
  filter(state == my_state) %>%
  filter(!is.na(kfr_pooled_p25), !is.na(count_pooled)) %>%
  summarize(mean = weighted.mean(kfr_pooled_p25, count_pooled)) %>%
  pull()

# C. Media ponderata NAZIONALE (Tutto il dataset)
national_avg <- data %>%
  filter(!is.na(kfr_pooled_p25), !is.na(count_pooled)) %>%
  summarize(mean = weighted.mean(kfr_pooled_p25, count_pooled)) %>%
  pull()

# --- STAMPA DEI RISULTATI ---
cat("\n--- CONFRONTO MOBILITÀ ASCENDENTE ---\n")
cat("Valore nel tuo Tract (Florence): $", round(tract_val, 2), "\n")
cat("Media South Carolina:           $", round(state_avg, 2), "\n")
cat("Media Nazionale USA:            $", round(national_avg, 2), "\n")
cat("--------------------------------------\n")

# Risposta alla domanda sulle "chance"
if (tract_val < national_avg) {
  cat("RISULTATO: I bambini in questo quartiere hanno PEGGIORI chance di scalare la scala sociale rispetto alla media nazionale.\n")
} else {
  cat("RISULTATO: I bambini in questo quartiere hanno MIGLIORI chance di scalare la scala sociale rispetto alla media nazionale.\n")
}
# --- ANALISI MOBILITÀ SOCIALE: DEFINITIVO ---

# 0. PULIZIA AMBIENTE
# Questo assicura che non ci siano vecchie variabili a interferire con i nuovi calcoli
rm(list = ls())

# Caricamento librerie
library(dplyr)
library(ggplot2)

# 1. CARICAMENTO DATI
data <- read.table("atlas_for R.csv", header = TRUE, sep = "\t", fill = TRUE)

# 2. PARAMETRI DI RIFERIMENTO
my_state <- 45; my_county <- 41; my_tract <- 1000

# 3. FUNZIONE PER LA DEVIAZIONE STANDARD PONDERATA
weighted_sd <- function(v, w) {
  mu <- weighted.mean(v, w, na.rm = TRUE)
  sqrt(weighted.mean((v - mu)^2, w, na.rm = TRUE))
}

# 4. CALCOLI (Media, SD e Conteggio Osservazioni N)

# Livello Tract specifico
tract_val <- data %>% 
  filter(state == my_state, county == my_county, tract == my_tract) %>% 
  pull(kfr_pooled_p25)

# Livello Contea
county_res <- data %>% 
  filter(state == my_state, county == my_county) %>% 
  filter(!is.na(kfr_pooled_p25), !is.na(count_pooled)) %>%
  summarize(mean = weighted.mean(kfr_pooled_p25, count_pooled), 
            sd = weighted_sd(kfr_pooled_p25, count_pooled),
            n = n())

# Livello Stato
state_res <- data %>% 
  filter(state == my_state) %>% 
  filter(!is.na(kfr_pooled_p25), !is.na(count_pooled)) %>%
  summarize(mean = weighted.mean(kfr_pooled_p25, count_pooled), 
            sd = weighted_sd(kfr_pooled_p25, count_pooled),
            n = n())

# Livello Nazionale
nat_res <- data %>% 
  filter(!is.na(kfr_pooled_p25), !is.na(count_pooled)) %>%
  summarize(mean = weighted.mean(kfr_pooled_p25, count_pooled), 
            sd = weighted_sd(kfr_pooled_p25, count_pooled),
            n = n())

# 5. CREAZIONE TABELLA RIASSUNTIVA 
final_table <- data.frame(
  Livello = c("Tract (45041001000)", "Florence County", "South Carolina", "USA (National)"),
  Media = c(tract_val, county_res$mean, state_res$mean, nat_res$mean),
  SD = c(NA, county_res$sd, state_res$sd, nat_res$sd),
  N_Tracts = c(1, county_res$n, state_res$n, nat_res$n)
)

# Visualizzazione risultati in console
cat("\n--- DETTAGLIO OSSERVAZIONI E RISULTATI --- \n")
print(final_table)

# 6. CREAZIONE GRAFICO
p <- ggplot(final_table, aes(x = reorder(Livello, Media), y = Media, fill = Livello)) +
  geom_bar(stat = "identity", width = 0.6) +
  geom_errorbar(aes(ymin = Media - SD, ymax = Media + SD), width = 0.2, alpha = 0.5) + 
  geom_text(aes(label = paste0("$", round(Media, 0))), vjust = -0.5, fontface = "bold") +
  scale_fill_brewer(palette = "Set1") +
  labs(title = "Confronto Mobilità: Media e Dispersione (SD)",
       subtitle = "Le barre d'errore indicano la variabilità (SD) tra i census tracts utilizzati",
       x = "", y = "Reddito Adulto Atteso ($)") +
  theme_minimal() + 
  theme(legend.position = "none")

# Visualizza e salva il grafico
print(p)
ggsave("analisi_finale_mobilita.png", plot = p, width = 8, height = 6)

###aggiungo osservazioni 
# --- ANALISI MOBILITÀ SOCIALE: DEFINITIVO ---

# 0. PULIZIA AMBIENTE
rm(list = ls())

# Caricamento librerie
library(dplyr)
library(ggplot2)

# 1. CARICAMENTO DATI
data <- read.table("atlas_for R.csv", header = TRUE, sep = "\t", fill = TRUE)

# 2. PARAMETRI DI RIFERIMENTO
my_state <- 45; my_county <- 41; my_tract <- 1000

# 3. FUNZIONE PER LA DEVIAZIONE STANDARD PONDERATA
weighted_sd <- function(v, w) {
  mu <- weighted.mean(v, w, na.rm = TRUE)
  sqrt(weighted.mean((v - mu)^2, w, na.rm = TRUE))
}

# 4. CALCOLI (Media, SD e Conteggio Osservazioni N)

# Livello Tract specifico
tract_val <- data %>% 
  filter(state == my_state, county == my_county, tract == my_tract) %>% 
  pull(kfr_pooled_p25)

# Livello Contea
county_res <- data %>% 
  filter(state == my_state, county == my_county) %>% 
  filter(!is.na(kfr_pooled_p25), !is.na(count_pooled)) %>%
  summarize(mean = weighted.mean(kfr_pooled_p25, count_pooled), 
            sd = weighted_sd(kfr_pooled_p25, count_pooled),
            n = n())

# Livello Stato
state_res <- data %>% 
  filter(state == my_state) %>% 
  filter(!is.na(kfr_pooled_p25), !is.na(count_pooled)) %>%
  summarize(mean = weighted.mean(kfr_pooled_p25, count_pooled), 
            sd = weighted_sd(kfr_pooled_p25, count_pooled),
            n = n())

# Livello Nazionale
nat_res <- data %>% 
  filter(!is.na(kfr_pooled_p25), !is.na(count_pooled)) %>%
  summarize(mean = weighted.mean(kfr_pooled_p25, count_pooled), 
            sd = weighted_sd(kfr_pooled_p25, count_pooled),
            n = n())

# 5. CREAZIONE TABELLA RIASSUNTIVA 
final_table <- data.frame(
  Livello = c("Tract (45041001000)", "Florence County", "South Carolina", "USA (National)"),
  Media = c(tract_val, county_res$mean, state_res$mean, nat_res$mean),
  SD = c(NA, county_res$sd, state_res$sd, nat_res$sd),
  N_Tracts = c(1, county_res$n, state_res$n, nat_res$n)
)

# Visualizzazione risultati in console
cat("\n--- DETTAGLIO OSSERVAZIONI E RISULTATI --- \n")
print(final_table)

# Numero totale di osservazioni (tutti i tracts nazionali)
N_tot <- nat_res$n

# 6. CREAZIONE GRAFICO con annotazione del totale N
p <- ggplot(final_table, aes(x = reorder(Livello, Media), y = Media, fill = Livello)) +
  geom_bar(stat = "identity", width = 0.6) +
  geom_errorbar(aes(ymin = Media - SD, ymax = Media + SD), width = 0.2, alpha = 0.5) + 
  geom_text(aes(label = paste0("$", round(Media, 0))), vjust = -0.5, fontface = "bold") +
  annotate("text",
           x = 2.5,
           y = max(final_table$Media) * 1.15,
           label = paste("Totale osservazioni (tracts):", N_tot),
           fontface = "italic",
           size = 4.5) +
  scale_fill_brewer(palette = "Set1") +
  labs(title = "Confronto Mobilità: Media e Dispersione (SD)",
       subtitle = "Le barre d'errore indicano la variabilità (SD) tra i census tracts utilizzati",
       x = "", y = "Reddito Adulto Atteso ($)") +
  theme_minimal() + 
  theme(legend.position = "none")

# Visualizza e salva il grafico
print(p)
ggsave("analisi_finale_mobilita.png", plot = p, width = 8, height = 6)


#######
#punto 6
# --- ANALISI MOBILITÀ: p25 vs p100 (DEFINITIVO) ---

# 0. PULIZIA AMBIENTE
rm(list = ls())

# Caricamento librerie
#install.packages("dplyr")
#install.packages("ggplot2")
#install.packages("tidyr")
library(dplyr)
library(ggplot2)
library(tidyr)

# 1. CARICAMENTO DATI
df_atlas <- read.table("atlas_for R.csv", header = TRUE, sep = "\t", fill = TRUE)

# 2. PARAMETRI
my_state <- 45; my_county <- 41; my_tract <- 1000

# 3. FUNZIONE SD PONDERATA
weighted_sd <- function(v, w) {
  mu <- weighted.mean(v, w, na.rm = TRUE)
  sqrt(weighted.mean((v - mu)^2, w, na.rm = TRUE))
}

# 4. CALCOLI E CONTEGGIO N
# Estrazione Tract
t_data <- df_atlas %>% 
  filter(state == my_state, county == my_county, tract == my_tract)

# Statistiche per livelli con conteggio osservazioni (n)
stats <- df_atlas %>%
  filter(!is.na(count_pooled), !is.na(kfr_pooled_p25), !is.na(kfr_pooled_p100)) %>%
  mutate(Livello = case_when(
    state == my_state & county == my_county ~ "Florence County",
    state == my_state ~ "South Carolina",
    TRUE ~ "National (USA)"
  )) %>%
  group_by(Livello) %>%
  summarize(
    Mean_p25  = weighted.mean(kfr_pooled_p25, count_pooled),
    SD_p25    = weighted_sd(kfr_pooled_p25, count_pooled),
    Mean_p100 = weighted.mean(kfr_pooled_p100, count_pooled),
    SD_p100   = weighted_sd(kfr_pooled_p100, count_pooled),
    N_Tracts  = n() # <--- Conteggio richiesto dal prof
  )

# Creazione tabella finale
tract_row <- data.frame(
  Livello = "Tract 45041001000", 
  Mean_p25 = t_data$kfr_pooled_p25, SD_p25 = NA, 
  Mean_p100 = t_data$kfr_pooled_p100, SD_p100 = NA, 
  N_Tracts = 1
)

final_table_p6 <- rbind(tract_row, stats)

# 5. STAMPA RISULTATI
cat("\n--- DETTAGLIO OSSERVAZIONI E COMPARAZIONE p25/p100 --- \n")
print(final_table_p6)

# 6. GRAFICO COMPARATIVO
plot_data <- final_table_p6 %>%
  select(Livello, Mean_p25, Mean_p100) %>%
  pivot_longer(cols = c(Mean_p25, Mean_p100), names_to = "Percentile", values_to = "Reddito")

p6 <- ggplot(plot_data, aes(x = reorder(Livello, Reddito), y = Reddito, fill = Percentile)) +
  geom_bar(stat = "identity", position = "dodge", width = 0.7) +
  scale_fill_manual(values = c("Mean_p100" = "#2c3e50", "Mean_p25" = "#e74c3c"), 
                    labels = c("Genitori Ricchi (p100)", "Genitori Poveri (p25)")) +
  geom_text(aes(label = round(Reddito, 0)), position = position_dodge(0.7), vjust = -0.5, size = 3.5, fontface = "bold") +
  labs(title = "Gap di Opportunità: Figli di Ricchi vs Poveri",
       subtitle = "Reddito atteso da adulti in base al percentile di partenza dei genitori",
       x = "", y = "Reddito Adulto Atteso ($)", fill = "Origine Familiare") +
  theme_minimal()

print(p6)
ggsave("confronto_p25_p100.png", plot = p6, width = 10, height = 6)

# 7. PULIZIA FINALE
rm(df_atlas, stats, tract_row, plot_data, t_data, weighted_sd)



#######
# --- ANALISI REGRESSIONE LINEARE (PUNTO 7) ---

# 0. PULIZIA AMBIENTE
rm(list = ls())

library(dplyr)
library(ggplot2)

# 1. CARICAMENTO DATI
df_atlas <- read.table("atlas_for R.csv", header = TRUE, sep = "\t", fill = TRUE)

# 2. FILTRO E CONTEGGIO
# Selezioniamo solo Florence County e rimuoviamo i dati mancanti
county_data <- df_atlas %>%
  filter(state == 45, county == 41) %>%
  filter(!is.na(kfr_pooled_p25), !is.na(kfr_pooled_p75))

n_obs <- nrow(county_data) # Numero di tracts usati

# 3. REGRESSIONE
model_county <- lm(kfr_pooled_p75 ~ kfr_pooled_p25, data = county_data)

# Stampa i risultati per il report
cat("\n--- DETTAGLIO REGRESSIONE FLORENCE COUNTY --- \n")
cat("Numero di osservazioni (N):", n_obs, "tracts\n")
print(summary(model_county))

# 4. GRAFICO DI REGRESSIONE CLASSICO
plot_reg <- ggplot(county_data, aes(x = kfr_pooled_p25, y = kfr_pooled_p75)) +
  geom_point(shape = 21, fill = "white", color = "black", size = 2) + # Punti classici
  geom_smooth(method = "lm", color = "black", linetype = "dashed", se = TRUE) + # Retta tratteggiata
  # Evidenzia il tuo tract con un simbolo diverso
  geom_point(data = filter(county_data, tract == 1000), color = "red", size = 4) +
  annotate("text", x = 23000, y = 50000, label = paste("R² =", round(summary(model_county)$r.squared, 3)), size = 5) +
  labs(title = "Regressione Lineare: Esiti p25 vs p75",
       subtitle = paste("Florence County (N =", n_obs, "tracts)"),
       x = "Reddito Atteso Adulto (Genitori p25)",
       y = "Reddito Atteso Adulto (Genitori p75)") +
  theme_bw() # Stile bianco e nero classico da pubblicazione

# Visualizza e salva
print(plot_reg)
ggsave("regressione_classica.png", plot = plot_reg, width = 7, height = 5)

# 5. PULIZIA FINALE
rm(df_atlas, county_data, n_obs, model_county)



###### punto 8
# --- ANALISI IMPATTO POVERTÀ DEL QUARTIERE (PUNTO 8) ---

# 0. PULIZIA AMBIENTE
rm(list = ls())
#install.packages("dplyr")
#install.packages("ggplot2")
library(dplyr)
library(ggplot2)

# 1. CARICAMENTO DATI
df_atlas <- read.table("atlas_for R.csv", header = TRUE, sep = "\t", fill = TRUE)

# 2. SELEZIONE VARIABILE: Quota di povertà nel 2010
var_scelta <- "poor_share2010" 

# 3. FILTRO PER SOUTH CAROLINA E DATI VALIDI
data_sub <- df_atlas %>%
  filter(state == 45) %>%
  filter(!is.na(get(var_scelta)), !is.na(kfr_pooled_p25), !is.na(kfr_pooled_p75))

# 4. DIVISIONE IN DUE GRUPPI (Basata sulla Mediana della povertà)
mediana_poverta <- median(data_sub[[var_scelta]], na.rm = TRUE)

data_sub <- data_sub %>%
  mutate(Gruppo = ifelse(get(var_scelta) > mediana_poverta, "Alta Povertà", "Bassa Povertà"))

# 5. TABELLA DI CONFRONTO 
confronto_poverta <- data_sub %>%
  group_by(Gruppo) %>%
  summarize(
    N_Tracts = n(),
    Media_Reddito_Figli_Poveri_p25 = mean(kfr_pooled_p25),
    Media_Reddito_Figli_Ricchi_p75 = mean(kfr_pooled_p75)
  )

cat("\n--- CONFRONTO BASATO SULLA POVERTÀ DEL QUARTIERE ---\n")
cat("Valore Mediana (Soglia):", mediana_poverta, "\n")
print(confronto_poverta)

# --- AGGIUNTA N NELLA LEGENDA ---
N_tot <- nrow(data_sub)

# 6. GRAFICO: Due rette di regressione a confronto
p8 <- ggplot(data_sub, aes(x = kfr_pooled_p25, y = kfr_pooled_p75, color = Gruppo)) +
  geom_point(alpha = 0.4, size = 1.5) +
  geom_smooth(method = "lm", se = TRUE) +
  scale_color_manual(values = c("Alta Povertà" = "#e74c3c", "Bassa Povertà" = "#2ecc71")) +
  labs(title = "Impatto della Povertà Locale sulla Mobilità Sociale",
       subtitle = paste("Confronto tra quartieri sopra/sotto la mediana di povertà"),
       x = "Esiti figli di famiglie povere (p25)",
       y = "Esiti figli di famiglie benestanti (p75)",
       color = paste("Livello Povertà Quartiere\n(N =", N_tot, ")")) +
  theme_minimal()

# Visualizza e salva
print(p8)
ggsave("confronto_gruppi_poverta.png", plot = p8, width = 8, height = 6)




###############
# aggiunta pendenze e povertà al PUNTO 8

# 1. PREPARAZIONE DATI (South Carolina)
data_sub <- df_atlas %>%
  filter(state == 45) %>%
  filter(!is.na(poor_share2010), !is.na(kfr_pooled_p25), !is.na(kfr_pooled_p75))

# 2. DIVISIONE IN GRUPPI
mediana_poverta <- median(data_sub$poor_share2010, na.rm = TRUE)
data_sub <- data_sub %>%
  mutate(Gruppo = ifelse(poor_share2010 > mediana_poverta, "Alta Povertà", "Bassa Povertà"))

# 3. CALCOLO DELLE PENDENZE (SLOPES)
mod_alta <- lm(kfr_pooled_p75 ~ kfr_pooled_p25, data = filter(data_sub, Gruppo == "Alta Povertà"))
mod_bassa <- lm(kfr_pooled_p75 ~ kfr_pooled_p25, data = filter(data_sub, Gruppo == "Bassa Povertà"))

pendenza_alta <- coef(mod_alta)[2]
pendenza_bassa <- coef(mod_bassa)[2]

# 4. STAMPA RISULTATI 
cat("\n--- RISULTATI FINALI PUNTO 8 --- \n")
cat("Soglia Mediana Povertà:", round(mediana_poverta, 3), "\n\n")

# Tabella medie
confronto <- data_sub %>%
  group_by(Gruppo) %>%
  summarize(N = n(), Media_p25 = mean(kfr_pooled_p25), Media_p75 = mean(kfr_pooled_p75))
print(confronto)

cat("\n--- ANALISI DELLE PENDENZE (SLOPE) --- \n")
cat("Pendenza (Alta Povertà):", round(pendenza_alta, 3), "\n")
cat("Pendenza (Bassa Povertà):", round(pendenza_bassa, 3), "\n")

# 5. GRAFICO
ggplot(data_sub, aes(x = kfr_pooled_p25, y = kfr_pooled_p75, color = Gruppo)) +
  geom_point(alpha = 0.3) +
  geom_smooth(method = "lm", se = TRUE) +
  scale_color_manual(values = c("Alta Povertà" = "#e74c3c", "Bassa Povertà" = "#2ecc71")) +
  labs(title = "Confronto Pendenze: Alta vs Bassa Povertà",
       subtitle = "Le rette mostrano come cambia la relazione p25-p75 tra i due gruppi",
       x = "Reddito Figli Poveri (p25)", y = "Reddito Figli Ricchi (p75)") +
  theme_minimal()

# 6. PULIZIA FINALE 
rm(data_sub, mod_alta, mod_bassa, pendenza_alta, pendenza_bassa, mediana_poverta)


#punto 9
# 1. Pulizia e Caricamento Librerie
library(ggplot2)
library(dplyr)

# 2. Caricamento Dati (Assicurati che il file sia nella cartella dello script)
# Se il file usa il tabulatore come separatore, usiamo sep = "\t"
df_atlas <- read.table("atlas_for R.csv", header = TRUE, sep = "\t", fill = TRUE)

# 3. Preparazione dati Nazionale (Filtro NA)
df_national <- df_atlas %>%
  filter(!is.na(kfr_pooled_p25), !is.na(kfr_pooled_p75))

# 4. Grafico Nazionale: Confronto Lineare vs Non-Parametrico
ggplot(df_national, aes(x = kfr_pooled_p25, y = kfr_pooled_p75)) +
  # Usiamo geom_bin2d per gestire l'enorme massa di dati (evita il sovraffollamento dei punti)
  geom_bin2d(bins = 100) + 
  scale_fill_gradient(low = "lightblue", high = "darkblue") +
  
  # Aggiungiamo la curva NON PARAMETRICA (LOESS) - ARANCIONE
  geom_smooth(method = "loess", color = "orange", linewidth = 1.5, se = FALSE) +
  
  # Aggiungiamo la linea di REGRESSIONE LINEARE (LM) - ROSSA (Tratteggiata per distinguerla)
  geom_smooth(method = "lm", color = "red", linewidth = 1, linetype = "dashed", se = FALSE) +
  
  labs(title = "Analisi della Linearità Nazionale: p25 vs p75",
       subtitle = "Confronto tra Pattern Reale (Arancione) e Modello Lineare (Rosso tratteggiato)",
       x = "Mobilità Figli Poveri (p25)",
       y = "Esiti Figli Benestanti (p75)",
       fill = "Densità Tracts") +
  theme_minimal()


#punto 10
# 1. Caricamento librerie
#install.packages("dplyr")
library(dplyr)

# 2. Caricamento dati
df_atlas <- read.table("atlas_for R.csv", header = TRUE, sep = "\t", fill = TRUE)

# 3. Preparazione dati per Florence County con i nomi corretti delle colonne
covariates_df <- df_atlas %>%
  filter(state == 45, county == 41) %>%
  select(kfr_pooled_p25, singleparent_share2010, poor_share2010, jobs_total_5mi_2015) %>%
  na.omit()

# 4. Definizione della funzione per estrarre Correlazione e CI 95%
get_corr_info <- function(var_name) {
  test <- cor.test(covariates_df$kfr_pooled_p25, covariates_df[[var_name]])
  return(data.frame(
    Variabile = var_name,
    Correlazione = round(as.numeric(test$estimate), 3),
    CI_Lower = round(test$conf.int[1], 3),
    CI_Upper = round(test$conf.int[2], 3),
    P_Value = format.pval(test$p.value, digits = 3)
  ))
}

# 5. Generazione Risultati con la nuova variabile jobs
risultati_cov <- bind_rows(
  get_corr_info("singleparent_share2010"),
  get_corr_info("poor_share2010"),
  get_corr_info("jobs_total_5mi_2015")
)

# Visualizzazione finale
print("Analisi delle Covariate per Florence County (p25):")
print(risultati_cov)


#punto 11
# 2. Caricamento dati
df_atlas <- read.table("atlas_for R.csv", header = TRUE, sep = "\t", fill = TRUE)

# 3. Preparazione dati 
df_final <- df_atlas %>%
  filter(state == 45, county == 41) %>%
  select(kfr_pooled_p25, 
         poor_share2010, 
         singleparent_share2010, 
         rent_twobed2015) %>% 
  na.omit()

# Numero osservazioni
n_obs <- nrow(df_final)

# 4. Regressione Multipla
modello_report <- lm(kfr_pooled_p25 ~ ., data = df_final)

# 5. Creazione della tabella
tabella_report <- tidy(modello_report, conf.int = TRUE) %>%
  rename(Variabile = term, 
         Coefficiente = estimate, 
         Std_Error = std.error,
         P_Value = p.value) %>%
  mutate(across(where(is.numeric), ~ round(., 4)))

# 6. Output Risultati
print("--- TABELLA DI REGRESSIONE FINALE PER IL REPORT ---")
print(tabella_report)

r_sq <- summary(modello_report)$r.squared
print(paste("R-squared del modello:", round(r_sq, 4)))

# Aggiunta osservazioni
print(paste("Numero di osservazioni utilizzate:", n_obs))


