# =========================================================================
# Netzwerkanalyse (Teil 2): Netzwerk-Metriken extrahieren (Pre vs. Post)
# Datensatz: OPTIMAX (CBT-Gruppe)
# Basis-Skript: Laura Meine (2025) / Meine et al. (2024) / Spiller et al. (2021)
# =========================================================================

# -------------------------------------------------------------------------
# ------------------------ 1. Pakete laden --------------------------------
# -------------------------------------------------------------------------

if (!require("pacman")) install.packages("pacman")
pacman::p_load(tidyverse, # Datenaufbereitung und Zusammenführen
               qgraph)    # Berechnung der Zentralitätsmetriken

# -------------------------------------------------------------------------
# --------------- 2. Geschätzte Netzwerkmodelle laden ---------------------
# -------------------------------------------------------------------------

# Gespeicherte mlVAR-Modelle aus Teil 1 laden
load("mlVAR_CBT_pre.RData")  # lädt Objekt: res_pre
load("mlVAR_CBT_post.RData") # lädt Objekt: res_post

# Variablenliste aus Teil 1 definieren (15 Emotion/Verhalten + 4 Körper)
varLabs <- c(
  "anxious", "panicked", "worried", "irritable", "exhausted", "angry",
  "sad_depressed", "joyless", "cheerful", "happy", "hopeful", "balanced",
  "avoided_activity", "left_sit_bc_anxiety", "social_withdrawal",
  "tense", "tense_muscles", "tachycardia", "restless")

# Cluster-Zuordnung für Brücken-Metriken (Emotion/Verhalten vs. Körper)
emo_vars  <- varLabs[1:15]
phys_vars <- varLabs[16:19]

# -------------------------------------------------------------------------
# --------------- 3. Netzwerkdichte (Density) berechnen -------------------
# -------------------------------------------------------------------------
# Basiert auf Spiller et al. (2021):
# - density: Durchschnittliche absolute Kantenstärke über alle 361 Kanten
# - bridge_density: Durchschnittliche absolute Kantenstärke speziell zwischen
#   Emotionen/Verhalten (15 Items) & körperlichen Symptomen (4 Items)

extract_network_density <- function(network_obj, timepoint_label) {
  
  density_list        <- list()
  bridge_density_list <- list()
  
  # Schleife über alle Versuchspersonen (IDs)
  for (i in seq_along(network_obj$IDs)) {
    # Lag-1 Beta-Matrix aus 3D-Array (19 x 19 x 1) extrahieren
    beta_mat <- network_obj$results$Beta$subject[[i]][, , 1]
    rownames(beta_mat) <- varLabs
    colnames(beta_mat) <- varLabs
    
    # 1) Gesamtdichte (alle 19 x 19 = 361 Kanten inkl. Autokorrelationen)
    sum_abs <- sum(abs(beta_mat))
    n_obs   <- nrow(beta_mat) * ncol(beta_mat)
    density_list[[i]] <- sum_abs / n_obs
    
    # 2) Brücken-Dichte (nur Kanten zwischen Emotion/Verhalten & Körper)
    # Richtung A: Emotion/Verhalten (t-1) -> Körper (t) [4 x 15 = 60 Kanten]
    emo_to_phys <- sum(abs(beta_mat[phys_vars, emo_vars]))
    # Richtung B: Körper (t-1) -> Emotion/Verhalten (t) [15 x 4 = 60 Kanten]
    phys_to_emo <- sum(abs(beta_mat[emo_vars, phys_vars]))
    
    # Summe beider Richtungen geteilt durch alle 120 möglichen Brücken-Kanten
    bridge_density_list[[i]] <- (emo_to_phys + phys_to_emo) / (2 * length(emo_vars) * length(phys_vars))
  }
  
  # Ergebnis als Tibble zurückgeben
  tibble(
    id             = network_obj$IDs,
    timepoint      = timepoint_label,
    density        = unlist(density_list),
    bridge_density = unlist(bridge_density_list)
  )
}

# Dichte Pre & Post berechnen + kombinieren
density_pre  <- extract_network_density(res_pre,  "pre")
density_post <- extract_network_density(res_post, "post")
density_all  <- bind_rows(density_pre, density_post)

# Kurzer Check Mittelwerte Pre vs. Post (Gesamtdichte & Bruecken-Dichte)
density_all %>%
  group_by(timepoint) %>%
  summarise(
    M_density  = mean(density, na.rm = TRUE),
    SD_density = sd(density, na.rm = TRUE),
    M_bridge   = mean(bridge_density, na.rm = TRUE),
    SD_bridge  = sd(bridge_density, na.rm = TRUE))

# -------------------------------------------------------------------------
# --------------- 4. Knotenzentralität (Centrality) extrahieren -----------
# -------------------------------------------------------------------------
# Berechnet pro Person & Knoten:
# - bridge_in / bridge_out:           Absolute Brückensumme zum anderen Cluster
# - bridge_in_mean / bridge_out_mean: Durchschnitt pro Partner (15 vs. 4)
# - in_strength / out_strength:       Gesamt-Zentralität

extract_all_centralities <- function(network_obj, timepoint_label) {
  
  centrality_list <- list()
  
  for (i in seq_along(network_obj$IDs)) {
    # Lag-1 Beta-Matrix: Zeilen = Ziel (t), Spalten = Quelle (t-1)
    beta_mat <- network_obj$results$Beta$subject[[i]][, , 1]
    rownames(beta_mat) <- varLabs
    colnames(beta_mat) <- varLabs
    
    qg   <- qgraph(t(beta_mat), DoNotPlot = TRUE)
    cent <- centrality_auto(qg)
    
    node_cent <- cent$node.centrality %>%
      tibble::rownames_to_column("node")
    
    # Brücken-Zentralität zwischen beiden Symptom-Clustern
    diag(beta_mat) <- 0
    bridge_in       <- numeric(length(varLabs))
    bridge_out      <- numeric(length(varLabs))
    bridge_in_mean  <- numeric(length(varLabs))
    bridge_out_mean <- numeric(length(varLabs))
    
    for (v in seq_along(varLabs)) {
      if (varLabs[v] %in% emo_vars) {
        # Emotionales Symptom -> 4 körperliche Partner
        bridge_in[v]       <- sum(abs(beta_mat[v, phys_vars]))
        bridge_out[v]      <- sum(abs(beta_mat[phys_vars, v]))
        bridge_in_mean[v]  <- mean(abs(beta_mat[v, phys_vars]))
        bridge_out_mean[v] <- mean(abs(beta_mat[phys_vars, v]))
      } else {
        # Körperliches Symptom -> 15 emotionale/behaviorale Partner
        bridge_in[v]       <- sum(abs(beta_mat[v, emo_vars]))
        bridge_out[v]      <- sum(abs(beta_mat[emo_vars, v]))
        bridge_in_mean[v]  <- mean(abs(beta_mat[v, emo_vars]))
        bridge_out_mean[v] <- mean(abs(beta_mat[emo_vars, v]))
      }
    }
    
    centrality_list[[i]] <- tibble(
      id              = network_obj$IDs[i],
      timepoint       = timepoint_label,
      node            = varLabs,
      cluster         = ifelse(varLabs %in% emo_vars, "Emotion_Verhalten", "Koerper"),
      in_strength     = node_cent$InStrength,
      out_strength    = node_cent$OutStrength,
      bridge_in       = bridge_in,
      bridge_out      = bridge_out,
      bridge_in_mean  = bridge_in_mean,
      bridge_out_mean = bridge_out_mean
    )
  }
  
  bind_rows(centrality_list)
}

# Zentralitäten für alle 19 Knoten zu beiden Zeitpunkten extrahieren
centrality_pre  <- extract_all_centralities(res_pre,  "pre")
centrality_post <- extract_all_centralities(res_post, "post")
centrality_all  <- bind_rows(centrality_pre, centrality_post)

# Übersicht Brücken-Zentralität (Emotion <-> Körper)
bridge_summary <- centrality_all %>%
  group_by(node, cluster, timepoint) %>%
  summarise(
    Out      = mean(bridge_out,      na.rm = TRUE),
    In       = mean(bridge_in,       na.rm = TRUE),
    Out_mean = mean(bridge_out_mean, na.rm = TRUE),
    In_mean  = mean(bridge_in_mean,  na.rm = TRUE),
    .groups = "drop"
  ) %>%
  pivot_wider(names_from = timepoint, values_from = c(Out, In, Out_mean, In_mean)) %>%
  mutate(
    Diff_Out = Out_post - Out_pre,
    Diff_In  = In_post  - In_pre
  ) %>%
  mutate(across(where(is.numeric), ~ round(.x, 3))) %>%
  arrange(desc(Out_pre))

print(bridge_summary, n = 19)

# -------------------------------------------------------------------------
# --------------- 5. Statistische Prä-Post-Vergleiche (Signifikanz) -------
# -------------------------------------------------------------------------

# A) Deskriptive Kennwerte (M & SD) & gepaarte t-Tests für Brücken- & Gesamtdichte
density_summary_apa <- density_all %>%
  group_by(timepoint) %>%
  summarise(
    M_density  = round(mean(density, na.rm = TRUE), 4),
    SD_density = round(sd(density, na.rm = TRUE), 4),
    M_bridge   = round(mean(bridge_density, na.rm = TRUE), 4),
    SD_bridge  = round(sd(bridge_density, na.rm = TRUE), 4)
  )

density_wide <- density_all %>%
  pivot_wider(names_from = timepoint, values_from = c(density, bridge_density))

t_density <- t.test(density_wide$density_post, density_wide$density_pre, paired = TRUE)
t_bridge  <- t.test(density_wide$bridge_density_post, density_wide$bridge_density_pre, paired = TRUE)

cat("\n--- 1. BRÜCKEN-DICHTE & GESAMTDICHTE (M, SD & gepaarte t-Tests) ---\n")
print(density_summary_apa)
print(t_bridge)
print(t_density)

# B) Hilfsfunktion für gepaarte Zentralitäts-Tests
run_paired_centrality_tests <- function(df, out_col, in_col) {
  df %>%
    select(id, timepoint, node, cluster, out_val = all_of(out_col), in_val = all_of(in_col)) %>%
    pivot_wider(
      names_from  = timepoint,
      values_from = c(out_val, in_val)
    ) %>%
    group_by(node, cluster) %>%
    summarise(
      # Out-Richtung (t-1 -> t)
      M_out_pre   = mean(out_val_pre, na.rm = TRUE),
      SD_out_pre  = sd(out_val_pre, na.rm = TRUE),
      M_out_post  = mean(out_val_post, na.rm = TRUE),
      SD_out_post = sd(out_val_post, na.rm = TRUE),
      t_out       = t.test(out_val_post, out_val_pre, paired = TRUE)$statistic,
      p_out       = t.test(out_val_post, out_val_pre, paired = TRUE)$p.value,
      d_out       = mean(out_val_post - out_val_pre, na.rm = TRUE) / 
        sd(out_val_post - out_val_pre, na.rm = TRUE),
      
      # In-Richtung (t-1 -> t)
      M_in_pre    = mean(in_val_pre, na.rm = TRUE),
      SD_in_pre   = sd(in_val_pre, na.rm = TRUE),
      M_in_post   = mean(in_val_post, na.rm = TRUE),
      SD_in_post  = sd(in_val_post, na.rm = TRUE),
      t_in        = t.test(in_val_post, in_val_pre, paired = TRUE)$statistic,
      p_in        = t.test(in_val_post, in_val_pre, paired = TRUE)$p.value,
      d_in        = mean(in_val_post - in_val_pre, na.rm = TRUE) / 
        sd(in_val_post - in_val_pre, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      p_out_fdr = p.adjust(p_out, method = "fdr"),
      p_in_fdr  = p.adjust(p_in,  method = "fdr")
    ) %>%
    mutate(across(where(is.numeric), ~ round(.x, 3))) %>%
    arrange(p_out_fdr)
}

# Signifikanztests für BRÜCKEN-Zentralität (Summen & partner-normalisierte Mittelwerte)
sig_bridge_centrality      <- run_paired_centrality_tests(centrality_all, "bridge_out", "bridge_in")
sig_bridge_centrality_mean <- run_paired_centrality_tests(centrality_all, "bridge_out_mean", "bridge_in_mean")

cat("\n--- 2. BRÜCKEN-ZENTRALITÄT (Out & In getrennt angezeigt) ---\n")
sig_bridge_centrality %>%
  select(node, cluster, M_out_pre, SD_out_pre, M_out_post, SD_out_post, t_out, p_out_fdr, d_out) %>%
  print(n = 19)

sig_bridge_centrality %>%
  select(node, cluster, M_in_pre, SD_in_pre, M_in_post, SD_in_post, t_in, p_in_fdr, d_in) %>%
  arrange(p_in_fdr) %>%
  print(n = 19)

# -------------------------------------------------------------------------
# --------------- 6. Ergebnisse speichern ---------------------------------
# -------------------------------------------------------------------------

write.csv(density_all,                "CBT_density_pre_post.csv",                    row.names = FALSE)
write.csv(centrality_all,             "CBT_centrality_pre_post.csv",                 row.names = FALSE)
write.csv(sig_bridge_centrality,      "CBT_significance_bridge_centrality.csv",      row.names = FALSE)
write.csv(sig_bridge_centrality_mean, "CBT_significance_bridge_centrality_mean.csv", row.names = FALSE)