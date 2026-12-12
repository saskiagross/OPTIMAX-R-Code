# =========================================================================
# Netzwerkanalyse: Emotionale und körperliche Angstsymptome (Pre vs. Post)
# Datensatz: OPTIMAX (CBT-Gruppe)
# Basis-Skript: Laura Meine (2025) / Borsboom et al. (2021)
# =========================================================================

# -------------------------------------------------------------------------
# ------------------------1. Paket laden ----------------------------------
# -------------------------------------------------------------------------

if (!require("pacman")) install.packages("pacman")
pacman::p_load(tidyverse, # Datenaufbereitung und Filtern
               mlVAR,     # Multilevel Vector Autoregression (EMA-Netzwerke)
               qgraph)    # Visualisierung und Kanten-Extraktion

# -------------------------------------------------------------------------
# --------------- 2. Daten laden & vorbereiten --------------------------
# -------------------------------------------------------------------------

# Daten laden
data <- read.csv("OPTIMAX_anonymised.csv", header = TRUE)

# Kurzer Check Gruppen- & Zeitpunktausprägungen im Datensatz
table(data$group, data$timepoint)
head(data)

# Relevante Variablen: 15 emotionale/Verhaltens-Items + 4 körperliche Symptome
varLabs <- c(
  # Emotionale/kognitive Angst- & Affekt-Items (12)
  "anxious", "panicked", "worried", "irritable", "exhausted", "angry",
  "sad_depressed", "joyless", "cheerful", "happy", "hopeful", "balanced",
  # Vermeidungsverhalten (3)
  "avoided_activity", "left_sit_bc_anxiety", "social_withdrawal",
  # Körperliche Symptome (4)
  "tense", "tense_muscles", "tachycardia", "restless")

# Sicherheitscheck: Existieren alle 19 Variablen im Datensatz?
all(varLabs %in% names(data))

# Zuerst  sauberen Teildatensatz nur für CBT-Gruppe erstellen
# (inkl. id, day, beep, timepoint und 19 Netzwerkvariablen)
data_cbt <- data %>%
  filter(group == "CBT") %>%
  select(id, day, beep, timepoint, all_of(varLabs))

# Danach für getrennte Netzwerkschaetzung in Pre & Post aufteilen
data_pre  <- data_cbt %>% filter(timepoint == "pre")
data_post <- data_cbt %>% filter(timepoint == "post")

# -------------------------------------------------------------------------
# --------------3. Netzwerkmodelle Prä & Post schätzen --------------------
# -------------------------------------------------------------------------

# 3a. Modell PRE (vor Therapie)
res_pre <- mlVAR(data_pre,
                 vars = varLabs,
                 idvar = "id",
                 dayvar = "day",
                 beepvar = "beep",
                 lags = 1,          # Lag-1: Zusammenhang von Zeitpunkt t-1 zu t
                 scale = TRUE,      # Variablen standardisieren
                 scaleWithin = FALSE)

summary(res_pre)
save(res_pre, file = "mlVAR_CBT_pre.RData")

# 3b. Modell POST (nach Therapie)
res_post <- mlVAR(data_post,
                  vars = varLabs,
                  idvar = "id",
                  dayvar = "day",
                  beepvar = "beep",
                  lags = 1,
                  scale = TRUE,
                  scaleWithin = FALSE)

summary(res_post)
save(res_post, file = "mlVAR_CBT_post.RData")

# -------------------------------------------------------------------------
# ------4. Signifikante Netzwerke extrahieren & Layout angleichen ---------
# -------------------------------------------------------------------------

# Gruppierung  19 Knoten für  farbliche Trennung im Plot
# Gruppe 1: Emotionen & Verhalten (Position 1 bis 15 in varLabs)
# Gruppe 2: Körperliche Symptome (Position 16 bis 19 in varLabs)
gr <- list(
  "Emotionen & Verhalten" = 1:15,
  "Koerperliche Symptome" = 16:19)

# Kurze Labels für Knoten im Plot
varLabs_plot <- c(
  "anx", "panic", "worry", "irrit", "exh", "angry",
  "sad", "joyl", "cheer", "happy", "hope", "bal",
  "avoid", "left", "withdr",
  "tense", "musc", "tachy", "restl")

# Signifikante Teilnetzwerke extrahieren
cont_pre  <- getNet(res_pre,  "contemporaneous", nonsig = "hide", rule = "and")
temp_pre  <- getNet(res_pre,  "temporal",        nonsig = "hide")

cont_post <- getNet(res_post, "contemporaneous", nonsig = "hide", rule = "and")
temp_post <- getNet(res_post, "temporal",        nonsig = "hide")

# Gemeinsames Layout berechnen, damit Knoten in Pre & Post exakt gleich liegen
L_shared <- averageLayout(cont_pre, cont_post, temp_pre, temp_post)
# cheer (9) minimal nach links-unten und happy (10) minimal nach rechts-oben schieben
L_shared[9, ]  <- L_shared[9, ]  + c(-0.08, -0.06)
L_shared[10, ] <- L_shared[10, ] + c( 0.06,  0.05)

# -------------------------------------------------------------------------
# -----------------5. Netzwerke plotten & speichern -----------------------
# -------------------------------------------------------------------------

# Plot 1: Contemporaneous Networks (Pre vs. Post)
pdf("Networks_Contemporaneous_Pre_Post.pdf", width = 13, height = 6)
par(mfrow = c(1, 2)) # 1 Zeile, 2 Spalten für direkten Vergleich

qgraph(cont_pre,
       layout = L_shared,
       title = "Contemporaneous: Pre-CBT",
       groups = gr,
       theme = "colorblind",              # positive Kanten = blau, negative = rot
       color = c("gray70", "orange"),     # Hellgrau (Emotion) & Goldgelb (Körper)
       negDashed = FALSE,
       legend = FALSE,
       labels = varLabs_plot,
       label.scale.equal = TRUE,
       label.prop = 0.90,
       node.width = 0.90,
       border.color = "black",
       edge.width = 1.5,
       mar = c(3, 2, 3, 2),
       maximum = 0.45)

qgraph(cont_post,
       layout = L_shared,
       title = "Contemporaneous: Post-CBT",
       groups = gr,
       theme = "colorblind",               
       color = c("gray70", "orange"),     
       negDashed = FALSE,
       legend = FALSE,                      
       labels = varLabs_plot,
       label.scale.equal = TRUE,
       label.prop = 0.90,
       node.width = 0.90,
       border.color = "black",
       edge.width = 1.5,
       mar = c(3, 2, 3, 2),
       maximum = 0.45)

dev.off()

# Plot 2: Temporal Networks (Pre vs. Post)
pdf("Networks_Temporal_Pre_Post.pdf", width = 13, height = 6)
par(mfrow = c(1, 2))

qgraph(temp_pre,
       layout = L_shared,
       title = "Temporal (Lag-1): Pre-CBT",
       groups = gr,
       theme = "colorblind",               
       color = c("gray70", "orange"), 
       diag = TRUE,
       fade = TRUE,
       negDashed = FALSE,
       legend = FALSE,
       labels = varLabs_plot,
       label.scale.equal = TRUE,
       label.prop = 0.90,
       node.width = 0.90,
       border.color = "black",
       edge.width = 1.5,
       asize = 3,
       curve = 0.25,
       curveAll = TRUE,
       maximum = 0.45,
       mar = c(3, 2, 3, 2))

qgraph(temp_post,
       layout = L_shared,
       title = "Temporal (Lag-1): Post-CBT",
       groups = gr,
       theme = "colorblind",               
       color = c("gray70", "orange"), 
       diag = TRUE,
       fade = TRUE,
       negDashed = FALSE,
       legend = FALSE,
       labels = varLabs_plot,
       label.scale.equal = TRUE,
       label.prop = 0.90,
       node.width = 0.90,
       border.color = "black",
       edge.width = 1.5,
       asize = 3,
       curve = 0.25,
       curveAll = TRUE,
       maximum = 0.45,
       mar = c(3, 2, 3, 2))
       
dev.off()

# blue edges = positive connections; red edges = negative connections
# width of edges = strength of connection

# -------------------------------------------------------------------------
# ------------------- 6. Brücken-Kanten extrahieren -----------------------
# -------------------------------------------------------------------------

emo_vars  <- varLabs[1:15]
phys_vars <- varLabs[16:19]

# 1) Ungefilterte Koeffizienten (nonsig = "show") für exakte Tabellen & Differenzen
cont_pre_all  <- getNet(res_pre,  "contemporaneous", nonsig = "show", rule = "and")
cont_post_all <- getNet(res_post, "contemporaneous", nonsig = "show", rule = "and")
temp_pre_all  <- getNet(res_pre,  "temporal",        nonsig = "show")
temp_post_all <- getNet(res_post, "temporal",        nonsig = "show")

# Dimensionen einmalig beschriften
for (m in c("cont_pre_all", "cont_post_all", "cont_pre", "cont_post",
            "temp_pre_all", "temp_post_all", "temp_pre", "temp_post")) {
  tmp <- get(m)
  dimnames(tmp) <- list(varLabs, varLabs)
  assign(m, tmp)}

# 2) Zeitgleiche Brücken (Contemporaneous: alle 60 Paare zwischen Körper & Emotion)
bridges_cont <- expand.grid(
  Koerper_Item = phys_vars,
  Emotion_Item = emo_vars,
  stringsAsFactors = FALSE
) %>%
  as_tibble() %>%
  mutate(
    Weight_Pre  = map2_dbl(Koerper_Item, Emotion_Item, ~ round(cont_pre_all[.x, .y], 3)),
    Sig_Pre     = map2_lgl(Koerper_Item, Emotion_Item, ~ cont_pre[.x, .y] != 0),
    Weight_Post = map2_dbl(Koerper_Item, Emotion_Item, ~ round(cont_post_all[.x, .y], 3)),
    Sig_Post    = map2_lgl(Koerper_Item, Emotion_Item, ~ cont_post[.x, .y] != 0),
    Diff        = map2_dbl(Koerper_Item, Emotion_Item, ~ round(cont_post_all[.x, .y] - cont_pre_all[.x, .y], 3))
  ) %>%
  arrange(desc(pmax(abs(Weight_Pre), abs(Weight_Post))))

# 3) Zeitversetzte Brücken (Temporal Lag-1: alle 120 gerichteten Pfade)
bridges_temp <- expand.grid(
  Quelle_t1 = varLabs,
  Ziel_t    = varLabs,
  stringsAsFactors = FALSE
) %>%
  as_tibble() %>%
  mutate(
    Richtung = case_when(
      Quelle_t1 %in% phys_vars & Ziel_t %in% emo_vars  ~ "Koerper_t1 -> Emotion_t",
      Quelle_t1 %in% emo_vars  & Ziel_t %in% phys_vars ~ "Emotion_t1 -> Koerper_t",
      TRUE ~ NA_character_
    ),
    Weight_Pre  = round(as.vector(temp_pre_all), 3),
    Sig_Pre     = as.vector(temp_pre) != 0,
    Weight_Post = round(as.vector(temp_post_all), 3),
    Sig_Post    = as.vector(temp_post) != 0,
    Diff        = round(as.vector(temp_post_all - temp_pre_all), 3)
  ) %>%
  filter(!is.na(Richtung)) %>%
  arrange(desc(pmax(abs(Weight_Pre), abs(Weight_Post))))

# Ergebnisse anzeigen & speichern
print(bridges_cont, n = 60)
print(bridges_temp, n = 30)

write.csv(bridges_cont, "CBT_bridges_contemporaneous.csv", row.names = FALSE)
write.csv(bridges_temp, "CBT_bridges_temporal.csv",       row.names = FALSE)

