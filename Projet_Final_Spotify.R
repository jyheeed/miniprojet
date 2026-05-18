############################################################
# PROJET STATISTIQUE FROM SCRATCH
# Analyse des chansons Spotify selon l'humeur musicale
# Dataset : genres_v2.csv
############################################################

############################
# 0. PACKAGES
############################

packages <- c(
  "tidyverse",
  "ggplot2",
  "FactoMineR",
  "factoextra",
  "corrplot",
  "car",
  "lmtest",
  "sandwich",
  "cluster"
)

installed <- rownames(installed.packages())

for (p in packages) {
  if (!(p %in% installed)) {
    install.packages(p, dependencies = TRUE)
  }
}

library(tidyverse)
library(ggplot2)
library(FactoMineR)
library(factoextra)
library(corrplot)
library(car)
library(lmtest)
library(sandwich)
library(cluster)

theme_set(theme_minimal(base_size = 13))


############################
# 1. DOSSIERS
############################

project_dir <- getwd()

data_dir <- file.path(project_dir, "data")
output_dir <- file.path(project_dir, "outputs")
plot_dir <- file.path(output_dir, "plots")

dir.create(data_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(plot_dir, showWarnings = FALSE, recursive = TRUE)


############################
# 2. IMPORTATION DES DONNEES
############################

data_file <- file.path(data_dir, "genres_v2.csv")

if (!file.exists(data_file)) {
  message("Fichier data/genres_v2.csv introuvable.")
  message("Choisissez manuellement le fichier genres_v2.csv.")
  data_file <- file.choose()
}

spotify <- read.csv(
  data_file,
  stringsAsFactors = FALSE,
  check.names = TRUE
)

capture.output(
  colnames(spotify),
  str(spotify),
  summary(spotify),
  file = file.path(output_dir, "01_structure_dataset.txt")
)


############################
# 3. NETTOYAGE
############################

numeric_cols <- c(
  "danceability",
  "energy",
  "loudness",
  "speechiness",
  "acousticness",
  "instrumentalness",
  "liveness",
  "valence",
  "tempo",
  "duration_ms"
)

required_cols <- c(
  numeric_cols,
  "key",
  "mode",
  "time_signature",
  "genre"
)

missing_cols <- setdiff(required_cols, colnames(spotify))

if (length(missing_cols) > 0) {
  stop(paste(
    "Colonnes manquantes :",
    paste(missing_cols, collapse = ", ")
  ))
}

spotify[numeric_cols] <- lapply(spotify[numeric_cols], as.numeric)

optional_text_cols <- intersect(c("song_name", "title"), colnames(spotify))

spotify_data <- spotify %>%
  select(all_of(c(required_cols, optional_text_cols))) %>%
  drop_na(all_of(required_cols)) %>%
  mutate(
    duration_min = duration_ms / 60000,
    genre = as.factor(genre),
    key = as.factor(key),
    mode = factor(mode, levels = c(0, 1), labels = c("Minor", "Major")),
    time_signature = as.factor(time_signature)
  ) %>%
  filter(
    duration_min > 0,
    tempo > 0
  )

write.csv(
  spotify_data,
  file.path(output_dir, "spotify_data_clean.csv"),
  row.names = FALSE
)


############################
# 4. CREATION DE LA VARIABLE MOOD
############################

spotify_data <- spotify_data %>%
  mutate(
    mood = case_when(
      energy >= 0.6 & valence >= 0.6 ~ "Happy",
      energy >= 0.6 & valence < 0.6 ~ "Energetic",
      energy < 0.6 & valence >= 0.6 ~ "Relax",
      TRUE ~ "Sad"
    ),
    mood = factor(
      mood,
      levels = c("Sad", "Relax", "Energetic", "Happy")
    )
  )

mood_distribution <- spotify_data %>%
  count(mood) %>%
  mutate(
    percentage = round(100 * n / sum(n), 2),
    label = paste0(n, " (", percentage, "%)")
  )

print(mood_distribution)

write.csv(
  mood_distribution,
  file.path(output_dir, "02_distribution_mood.csv"),
  row.names = FALSE
)


############################
# 5. ANALYSE DESCRIPTIVE
############################

capture.output(
  summary(spotify_data),
  file = file.path(output_dir, "03_summary_spotify_data.txt")
)

p1 <- ggplot(mood_distribution, aes(x = mood, y = n, fill = mood)) +
  geom_col() +
  geom_text(aes(label = label), vjust = -0.3, size = 4) +
  expand_limits(y = max(mood_distribution$n) * 1.15) +
  labs(
    title = "Répartition des humeurs musicales",
    x = "Humeur",
    y = "Nombre de chansons"
  )

ggsave(
  file.path(plot_dir, "01_repartition_mood.png"),
  p1,
  width = 9,
  height = 5.5,
  dpi = 300
)

p2 <- ggplot(spotify_data, aes(x = energy)) +
  geom_histogram(bins = 30, fill = "skyblue", color = "black") +
  labs(
    title = "Distribution de l'énergie des chansons",
    x = "Energy",
    y = "Nombre de chansons"
  )

ggsave(
  file.path(plot_dir, "02_distribution_energy.png"),
  p2,
  width = 9,
  height = 5.5,
  dpi = 300
)

p3 <- ggplot(spotify_data, aes(x = valence)) +
  geom_histogram(bins = 30, fill = "orange", color = "black") +
  labs(
    title = "Distribution de la valence des chansons",
    x = "Valence",
    y = "Nombre de chansons"
  )

ggsave(
  file.path(plot_dir, "03_distribution_valence.png"),
  p3,
  width = 9,
  height = 5.5,
  dpi = 300
)

p4 <- ggplot(spotify_data, aes(x = mood, y = energy, fill = mood)) +
  geom_boxplot(outlier.alpha = 0.3) +
  labs(
    title = "Energy selon l'humeur",
    x = "Humeur",
    y = "Energy"
  )

ggsave(
  file.path(plot_dir, "04_boxplot_energy_mood.png"),
  p4,
  width = 9,
  height = 5.5,
  dpi = 300
)

p5 <- ggplot(spotify_data, aes(x = mood, y = valence, fill = mood)) +
  geom_boxplot(outlier.alpha = 0.3) +
  labs(
    title = "Valence selon l'humeur",
    x = "Humeur",
    y = "Valence"
  )

ggsave(
  file.path(plot_dir, "05_boxplot_valence_mood.png"),
  p5,
  width = 9,
  height = 5.5,
  dpi = 300
)

set.seed(123)

spotify_sample <- spotify_data %>%
  slice_sample(n = min(5000, nrow(spotify_data)))

p6 <- ggplot(spotify_sample, aes(x = energy, y = valence, color = mood)) +
  geom_point(alpha = 0.5) +
  geom_vline(xintercept = 0.6, linetype = "dashed") +
  geom_hline(yintercept = 0.6, linetype = "dashed") +
  labs(
    title = "Relation entre Energy et Valence",
    subtitle = "Les lignes pointillées représentent le seuil utilisé pour créer les humeurs",
    x = "Energy",
    y = "Valence"
  )

ggsave(
  file.path(plot_dir, "06_energy_valence_mood.png"),
  p6,
  width = 9,
  height = 6,
  dpi = 300
)


############################
# 6. MATRICE DE CORRELATION
############################

numeric_data <- spotify_data %>%
  select(
    danceability,
    energy,
    loudness,
    speechiness,
    acousticness,
    instrumentalness,
    liveness,
    valence,
    tempo,
    duration_min
  )

cor_matrix <- cor(numeric_data, use = "complete.obs")

write.csv(
  round(cor_matrix, 3),
  file.path(output_dir, "04_correlation_matrix.csv"),
  row.names = TRUE
)

png(
  file.path(plot_dir, "07_correlation_heatmap.png"),
  width = 1100,
  height = 900
)

corrplot(
  cor_matrix,
  method = "color",
  type = "upper",
  tl.col = "black",
  tl.srt = 45,
  addCoef.col = "black",
  number.cex = 0.75
)

dev.off()


############################
# 7. REGRESSION SIMPLE
############################

model_simple_energy <- lm(
  valence ~ energy,
  data = spotify_data
)

capture.output(
  summary(model_simple_energy),
  file = file.path(output_dir, "05_regression_simple_valence_energy.txt")
)

p7 <- ggplot(spotify_sample, aes(x = energy, y = valence)) +
  geom_point(alpha = 0.3) +
  geom_smooth(method = "lm", se = TRUE, color = "red") +
  labs(
    title = "Régression simple : Valence en fonction de Energy",
    x = "Energy",
    y = "Valence"
  )

ggsave(
  file.path(plot_dir, "08_regression_simple_energy_valence.png"),
  p7,
  width = 9,
  height = 5.5,
  dpi = 300
)

model_simple_dance <- lm(
  valence ~ danceability,
  data = spotify_data
)

capture.output(
  summary(model_simple_dance),
  file = file.path(output_dir, "06_regression_simple_valence_danceability.txt")
)

p8 <- ggplot(spotify_sample, aes(x = danceability, y = valence)) +
  geom_point(alpha = 0.3) +
  geom_smooth(method = "lm", se = TRUE, color = "blue") +
  labs(
    title = "Régression simple : Valence en fonction de Danceability",
    x = "Danceability",
    y = "Valence"
  )

ggsave(
  file.path(plot_dir, "09_regression_simple_danceability_valence.png"),
  p8,
  width = 9,
  height = 5.5,
  dpi = 300
)


############################
# 8. REGRESSION MULTIPLE
############################

model_multiple <- lm(
  valence ~ danceability +
    energy +
    loudness +
    speechiness +
    acousticness +
    instrumentalness +
    liveness +
    tempo +
    duration_min,
  data = spotify_data
)

capture.output(
  summary(model_multiple),
  file = file.path(output_dir, "07_regression_multiple_valence.txt")
)

robust_multiple <- coeftest(
  model_multiple,
  vcov = vcovHC(model_multiple, type = "HC1")
)

capture.output(
  robust_multiple,
  file = file.path(output_dir, "08_regression_multiple_robust_se.txt")
)


############################
# 9. VERIFICATION DES HYPOTHESES
############################

png(
  file.path(plot_dir, "10_residus_regression_multiple.png"),
  width = 1100,
  height = 900
)

par(mfrow = c(2, 2))
plot(model_multiple)

dev.off()

vif_values <- vif(model_multiple)

capture.output(
  vif_values,
  file = file.path(output_dir, "09_vif_multicolinearite.txt")
)

bp_test <- bptest(model_multiple)

capture.output(
  bp_test,
  file = file.path(output_dir, "10_test_breusch_pagan.txt")
)

dw_test <- dwtest(model_multiple)

capture.output(
  dw_test,
  file = file.path(output_dir, "11_test_durbin_watson.txt")
)

set.seed(123)

residuals_sample <- sample(
  resid(model_multiple),
  size = min(5000, length(resid(model_multiple)))
)

shapiro_res <- shapiro.test(residuals_sample)

capture.output(
  shapiro_res,
  file = file.path(output_dir, "12_test_shapiro_residus.txt")
)


############################
# 10. REGRESSION LOGISTIQUE
############################

spotify_data <- spotify_data %>%
  mutate(
    happy_binary = ifelse(mood == "Happy", 1, 0)
  )

log_model <- glm(
  happy_binary ~ danceability +
    loudness +
    speechiness +
    acousticness +
    instrumentalness +
    liveness +
    tempo +
    duration_min,
  data = spotify_data,
  family = binomial(link = "logit"),
  control = list(maxit = 50)
)

capture.output(
  summary(log_model),
  file = file.path(output_dir, "13_regression_logistique_happy.txt")
)

odds_table <- data.frame(
  variable = names(coef(log_model)),
  odds_ratio = exp(coef(log_model))
)

write.csv(
  odds_table,
  file.path(output_dir, "14_odds_ratios_logistique.csv"),
  row.names = FALSE
)

log_pred_prob <- predict(log_model, type = "response")
log_pred_class <- ifelse(log_pred_prob >= 0.5, 1, 0)

confusion_matrix <- table(
  Observed = factor(spotify_data$happy_binary, levels = c(0, 1)),
  Predicted = factor(log_pred_class, levels = c(0, 1))
)

safe_div <- function(a, b) {
  ifelse(b == 0, NA, a / b)
}

TN <- confusion_matrix["0", "0"]
FP <- confusion_matrix["0", "1"]
FN <- confusion_matrix["1", "0"]
TP <- confusion_matrix["1", "1"]

accuracy <- safe_div(TP + TN, sum(confusion_matrix))
sensitivity <- safe_div(TP, TP + FN)
specificity <- safe_div(TN, TN + FP)
precision <- safe_div(TP, TP + FP)
f1_score <- safe_div(2 * precision * sensitivity, precision + sensitivity)
balanced_accuracy <- (sensitivity + specificity) / 2

metrics_logistique <- data.frame(
  Accuracy = as.numeric(accuracy),
  Sensitivity_Happy = as.numeric(sensitivity),
  Specificity_NonHappy = as.numeric(specificity),
  Precision_Happy = as.numeric(precision),
  F1_Happy = as.numeric(f1_score),
  Balanced_Accuracy = as.numeric(balanced_accuracy)
)

capture.output(
  confusion_matrix,
  metrics_logistique,
  file = file.path(output_dir, "15_performance_regression_logistique.txt")
)

write.csv(
  metrics_logistique,
  file.path(output_dir, "16_metrics_logistique_detaillees.csv"),
  row.names = FALSE
)


############################
# 11. MODELE NON LINEAIRE POLYNOMIAL
############################

model_linear_ev <- lm(
  valence ~ energy,
  data = spotify_data
)

model_poly_ev <- lm(
  valence ~ energy + I(energy^2),
  data = spotify_data
)

comparison_poly <- anova(model_linear_ev, model_poly_ev)

capture.output(
  summary(model_poly_ev),
  comparison_poly,
  file = file.path(output_dir, "17_modele_non_lineaire_polynomial.txt")
)

p9 <- ggplot(spotify_sample, aes(x = energy, y = valence)) +
  geom_point(alpha = 0.3) +
  geom_smooth(
    method = "lm",
    formula = y ~ x + I(x^2),
    se = TRUE,
    color = "darkblue"
  ) +
  labs(
    title = "Modèle polynomial : relation non linéaire entre Energy et Valence",
    x = "Energy",
    y = "Valence"
  )

ggsave(
  file.path(plot_dir, "11_modele_polynomial_energy_valence.png"),
  p9,
  width = 9,
  height = 5.5,
  dpi = 300
)


############################
# 12. ACP
############################

acp_vars <- c(
  "danceability",
  "energy",
  "loudness",
  "speechiness",
  "acousticness",
  "instrumentalness",
  "liveness",
  "valence",
  "tempo",
  "duration_min"
)

acp_data <- spotify_data %>%
  select(all_of(acp_vars))

res.pca <- PCA(
  acp_data,
  scale.unit = TRUE,
  graph = FALSE
)

write.csv(
  as.data.frame(res.pca$eig),
  file.path(output_dir, "18_acp_valeurs_propres.csv"),
  row.names = TRUE
)

write.csv(
  as.data.frame(res.pca$var$coord),
  file.path(output_dir, "19_acp_coordonnees_variables.csv"),
  row.names = TRUE
)

p10 <- fviz_eig(
  res.pca,
  addlabels = TRUE
) +
  labs(title = "ACP - Variance expliquée")

ggsave(
  file.path(plot_dir, "12_acp_variance_expliquee.png"),
  p10,
  width = 9,
  height = 5.5,
  dpi = 300
)

p11 <- fviz_pca_var(
  res.pca,
  col.var = "contrib",
  repel = TRUE
) +
  labs(title = "ACP - Cercle des corrélations")

ggsave(
  file.path(plot_dir, "13_acp_cercle_correlations.png"),
  p11,
  width = 9,
  height = 7,
  dpi = 300
)

pca_ind <- as.data.frame(res.pca$ind$coord[, 1:2])
colnames(pca_ind) <- c("Dim1", "Dim2")
pca_ind$mood <- spotify_data$mood

set.seed(123)

pca_ind_sample <- pca_ind %>%
  slice_sample(n = min(5000, nrow(pca_ind)))

p12 <- ggplot(pca_ind_sample, aes(x = Dim1, y = Dim2, color = mood)) +
  geom_point(alpha = 0.5) +
  stat_ellipse() +
  labs(
    title = "ACP - Projection des chansons selon l'humeur",
    x = "Dimension 1",
    y = "Dimension 2"
  )

ggsave(
  file.path(plot_dir, "14_acp_individus_mood.png"),
  p12,
  width = 9,
  height = 7,
  dpi = 300
)


############################
# 13. CLUSTERING
############################

scaled_acp <- scale(acp_data)

set.seed(123)

cluster_sample_index <- sample(
  seq_len(nrow(scaled_acp)),
  size = min(5000, nrow(scaled_acp))
)

scaled_sample <- scaled_acp[cluster_sample_index, ]

wss <- sapply(1:10, function(k) {
  kmeans(
    scaled_sample,
    centers = k,
    nstart = 10,
    iter.max = 50
  )$tot.withinss
})

wss_data <- data.frame(
  k = 1:10,
  wss = wss
)

write.csv(
  wss_data,
  file.path(output_dir, "20_clustering_wss_elbow.csv"),
  row.names = FALSE
)

p13 <- ggplot(wss_data, aes(x = k, y = wss)) +
  geom_line() +
  geom_point() +
  scale_x_continuous(breaks = 1:10) +
  labs(
    title = "Méthode du coude pour choisir le nombre de clusters",
    x = "Nombre de clusters",
    y = "Within Sum of Squares"
  )

ggsave(
  file.path(plot_dir, "15_clustering_methode_coude.png"),
  p13,
  width = 9,
  height = 5.5,
  dpi = 300
)

set.seed(123)

silhouette_index <- sample(
  seq_len(nrow(scaled_acp)),
  size = min(2000, nrow(scaled_acp))
)

scaled_sample_sil <- scaled_acp[silhouette_index, ]

silhouette_scores <- sapply(2:6, function(k) {
  km_tmp <- kmeans(
    scaled_sample_sil,
    centers = k,
    nstart = 10,
    iter.max = 50
  )
  mean(silhouette(km_tmp$cluster, dist(scaled_sample_sil))[, 3])
})

silhouette_data <- data.frame(
  k = 2:6,
  avg_silhouette = silhouette_scores
)

write.csv(
  silhouette_data,
  file.path(output_dir, "21_clustering_silhouette.csv"),
  row.names = FALSE
)

p14 <- ggplot(silhouette_data, aes(x = k, y = avg_silhouette)) +
  geom_line() +
  geom_point() +
  scale_x_continuous(breaks = 2:6) +
  labs(
    title = "Score silhouette moyen selon le nombre de clusters",
    x = "Nombre de clusters",
    y = "Silhouette moyenne"
  )

ggsave(
  file.path(plot_dir, "16_clustering_silhouette.png"),
  p14,
  width = 9,
  height = 5.5,
  dpi = 300
)

set.seed(123)

clusters <- kmeans(
  scaled_acp,
  centers = 4,
  nstart = 25,
  iter.max = 100
)

spotify_data$cluster <- factor(clusters$cluster)

cluster_summary <- spotify_data %>%
  group_by(cluster) %>%
  summarise(
    n = n(),
    mean_danceability = mean(danceability),
    mean_energy = mean(energy),
    mean_loudness = mean(loudness),
    mean_speechiness = mean(speechiness),
    mean_acousticness = mean(acousticness),
    mean_instrumentalness = mean(instrumentalness),
    mean_liveness = mean(liveness),
    mean_valence = mean(valence),
    mean_tempo = mean(tempo),
    mean_duration_min = mean(duration_min),
    .groups = "drop"
  )

write.csv(
  cluster_summary,
  file.path(output_dir, "22_cluster_summary.csv"),
  row.names = FALSE
)

table_cluster_mood <- table(
  Cluster = spotify_data$cluster,
  Mood = spotify_data$mood
)

write.csv(
  as.data.frame.matrix(table_cluster_mood),
  file.path(output_dir, "23_table_cluster_mood.csv")
)

cluster_plot <- pca_ind
cluster_plot$cluster <- spotify_data$cluster

set.seed(123)

cluster_plot_sample <- cluster_plot %>%
  slice_sample(n = min(5000, nrow(cluster_plot)))

p15 <- ggplot(cluster_plot_sample, aes(x = Dim1, y = Dim2, color = cluster)) +
  geom_point(alpha = 0.5) +
  stat_ellipse() +
  labs(
    title = "Clustering K-means projeté sur les deux premières dimensions ACP",
    x = "Dimension 1",
    y = "Dimension 2"
  )

ggsave(
  file.path(plot_dir, "17_clusters_acp.png"),
  p15,
  width = 9,
  height = 7,
  dpi = 300
)


############################
# 14. AFC
############################

table_genre_mood <- table(
  Genre = spotify_data$genre,
  Mood = spotify_data$mood
)

write.csv(
  as.data.frame.matrix(table_genre_mood),
  file.path(output_dir, "24_table_genre_mood.csv")
)

res.ca <- CA(
  table_genre_mood,
  graph = FALSE
)

write.csv(
  as.data.frame(res.ca$eig),
  file.path(output_dir, "25_afc_valeurs_propres.csv"),
  row.names = TRUE
)

p16 <- fviz_ca_biplot(
  res.ca,
  repel = TRUE
) +
  labs(title = "AFC - Relation entre genre musical et humeur")

ggsave(
  file.path(plot_dir, "18_afc_genre_mood.png"),
  p16,
  width = 11,
  height = 8,
  dpi = 300
)


############################
# 15. ACM
############################

spotify_cat <- spotify_data %>%
  mutate(
    tempo_cat = cut(
      tempo,
      breaks = c(-Inf, 90, 130, Inf),
      labels = c("Slow", "Medium", "Fast")
    ),
    duration_cat = cut(
      duration_min,
      breaks = c(-Inf, 3, 5, Inf),
      labels = c("Short", "Medium", "Long")
    ),
    dance_cat = cut(
      danceability,
      breaks = c(-Inf, 0.4, 0.7, Inf),
      labels = c("LowDance", "MediumDance", "HighDance")
    ),
    acoustic_cat = cut(
      acousticness,
      breaks = c(-Inf, 0.33, 0.66, Inf),
      labels = c("LowAcoustic", "MediumAcoustic", "HighAcoustic")
    )
  ) %>%
  select(
    mood,
    genre,
    mode,
    tempo_cat,
    duration_cat,
    dance_cat,
    acoustic_cat
  ) %>%
  drop_na()

set.seed(123)

spotify_cat_sample <- spotify_cat %>%
  slice_sample(n = min(8000, nrow(spotify_cat)))

res.mca <- MCA(
  spotify_cat_sample,
  graph = FALSE
)

write.csv(
  as.data.frame(res.mca$eig),
  file.path(output_dir, "26_acm_valeurs_propres.csv"),
  row.names = TRUE
)

p17 <- fviz_mca_biplot(
  res.mca,
  repel = TRUE
) +
  labs(title = "ACM - Analyse des variables qualitatives musicales")

ggsave(
  file.path(plot_dir, "19_acm_variables_qualitatives.png"),
  p17,
  width = 11,
  height = 8,
  dpi = 300
)


############################
# 16. INTERPRETATION AUTOMATIQUE
############################

interpretation <- c(
  "PROJET : Analyse statistique des chansons Spotify selon l'humeur musicale",
  "======================================================================",
  "",
  paste("Nombre de chansons analysees :", nrow(spotify_data)),
  "",
  "PROBLEMATIQUE :",
  "Dans quelle mesure les caracteristiques audio d'une chanson permettent-elles d'expliquer son humeur musicale et de differencier les genres musicaux ?",
  "",
  "CREATION DE LA VARIABLE MOOD :",
  "Happy : energy >= 0.6 et valence >= 0.6",
  "Energetic : energy >= 0.6 et valence < 0.6",
  "Relax : energy < 0.6 et valence >= 0.6",
  "Sad : energy < 0.6 et valence < 0.6",
  "",
  "REPARTITION DES HUMEURS :",
  paste(capture.output(print(mood_distribution)), collapse = "\n"),
  "",
  "ANALYSE DESCRIPTIVE :",
  "La distribution de energy montre si le dataset contient majoritairement des chansons dynamiques.",
  "La distribution de valence montre si les chansons ont une ambiance positive ou negative.",
  "Le graphique Energy-Valence montre visuellement les quatre zones de classification.",
  "",
  "CORRELATION :",
  "La matrice de correlation permet d'identifier les relations lineaires entre les variables audio.",
  "Relations importantes a commenter : energy/loudness, energy/acousticness, danceability/valence, instrumentalness/duration_min.",
  "",
  "REGRESSION SIMPLE :",
  "Le modele valence ~ energy permet de tester si l'energie explique la valence.",
  "Souvent, energy seule explique tres peu la valence.",
  "Le modele valence ~ danceability est ajoute car danceability est souvent plus liee a valence.",
  "",
  "REGRESSION MULTIPLE :",
  "Le modele multiple explique valence avec plusieurs variables audio.",
  "Il faut commenter le R2, les p-values et le signe des coefficients.",
  "",
  "VERIFICATION DES HYPOTHESES :",
  "VIF < 5 : pas de probleme grave de multicolinearite.",
  "Breusch-Pagan significatif : presence possible d'heteroscedasticite.",
  "Shapiro significatif : residus pas parfaitement normaux, mais le dataset est grand.",
  "Durbin-Watson : a commenter avec prudence car les donnees ne sont pas temporelles.",
  "",
  "REGRESSION LOGISTIQUE :",
  "Le modele predit Happy ou Non-Happy.",
  "Il faut commenter Accuracy, Sensitivity, Specificity, F1-score et Balanced Accuracy.",
  "L'accuracy seule peut etre trompeuse si les classes sont desequilibrees.",
  "",
  "ACP :",
  "L'ACP reduit les dimensions et permet de visualiser les profils musicaux.",
  "Le cercle des correlations aide a interpreter les axes.",
  "",
  "CLUSTERING :",
  "Le K-means cree quatre groupes de chansons a partir des variables audio.",
  "Comparer les clusters avec les moods pour voir si les groupes automatiques ressemblent aux humeurs.",
  "",
  "AFC :",
  "L'AFC etudie la relation entre genre musical et humeur.",
  "Les genres proches d'une humeur sur le graphique sont associes statistiquement a cette humeur.",
  "",
  "ACM :",
  "L'ACM analyse plusieurs variables qualitatives ensemble : mood, genre, mode, tempo_cat, duration_cat, dance_cat, acoustic_cat.",
  "",
  "CONCLUSION :",
  "Les caracteristiques audio permettent de decrire partiellement l'humeur musicale.",
  "Energy seule ne suffit pas a expliquer valence.",
  "La regression multiple, l'ACP, le clustering, l'AFC et l'ACM donnent une analyse plus complete.",
  "Limites : pas de paroles, pas de popularite, seuils simples pour mood, classes desequilibrees."
)

writeLines(
  interpretation,
  con = file.path(output_dir, "00_interpretation_complete.txt")
)


############################
# 17. SAUVEGARDE FINALE
############################

write.csv(
  spotify_data,
  file.path(output_dir, "spotify_final_with_mood_clusters.csv"),
  row.names = FALSE
)

cat("\n============================================================\n")
cat("ANALYSE TERMINEE AVEC SUCCES\n")
cat("Dossier projet :", project_dir, "\n")
cat("Resultats :", output_dir, "\n")
cat("Graphiques :", plot_dir, "\n")
cat("Fichier important a lire : outputs/00_interpretation_complete.txt\n")
cat("============================================================\n")