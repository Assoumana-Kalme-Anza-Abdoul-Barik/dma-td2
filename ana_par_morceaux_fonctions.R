#================================================
# Fonction : suppression colonne vide
#================================================
suppr_col_vide <- function(df) {
  df[, -ncol(df)]
}

#================================================
# Fonction : lecture d'un fichier QUANT
#================================================
lire_fichier <- function(f) {
  df <- read.csv(gzfile(f), header = TRUE, sep = ";")
  df <- suppr_col_vide(df)
  df
}

#================================================
# Fonction : statistiques de base sur un morceau
#================================================
stats_morceau <- function(f) {
  df <- lire_fichier(f)
  df_complet <- df[complete.cases(df), ]
  list(
    nbLignes      = nrow(df),
    nbNA          = sum(!complete.cases(df)),
    NAparVar      = colSums(is.na(df)),
    nbLignesComp  = nrow(df_complet),
    sval          = colSums(df_complet),
    sval2         = colSums(df_complet^2),
    Min           = apply(df_complet, 2, min),
    Max           = apply(df_complet, 2, max)
  )
}

#================================================
# Fonction : echantillonnage pour estimation quantiles
#================================================
echantillon_morceau <- function(f, taux = 0.01) {
  df <- lire_fichier(f)
  df <- df[complete.cases(df), ]
  n  <- nrow(df)
  idx <- sample(1:n, size = max(1, round(n * taux)), replace = FALSE)
  df[idx, ]
}