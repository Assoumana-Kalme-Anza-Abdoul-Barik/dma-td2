#================================================
# Repertoire des donnees
#================================================
rep_data <- path.expand("~air/data_sniram")

#================================================
# Liste des fichiers splittes de la forme P200901_split_???gz
#================================================
fichiers <- dir(rep_data, pattern = "^P200901_split_[a-z]{2}\\.gz$", full.names = TRUE)

#================================================
# Verification
#================================================
cat("Nombre de fichiers trouves :", length(fichiers), "\n")

#================================================
# Lecture du premier fichier pour verification
#================================================
premier_fichier <- fichiers[1]
df <- read.csv(gzfile(premier_fichier), header = TRUE, sep = ";")

# Suppression de la colonne vide (due au ; final)
df <- df[, -ncol(df)]

# Verification
cat("Dimensions :", nrow(df), "lignes,", ncol(df), "colonnes\n")
cat("Noms des colonnes :\n")
print(names(df))

#================================================
# Comptage du nombre de lignes et de lignes avec NA
# sur l'ensemble des fichiers splittes
#================================================
nbLignesTot <- 0
nbLignesNA  <- 0

for (f in fichiers) {
  df <- read.csv(gzfile(f), header = TRUE, sep = ";")
  df <- df[, -ncol(df)]  # suppression colonne vide
  nbLignesTot <- nbLignesTot + nrow(df)
  nbLignesNA  <- nbLignesNA  + sum(!complete.cases(df))
}

cat("Nombre total de lignes     :", nbLignesTot, "\n")
cat("Nombre de lignes avec NA   :", nbLignesNA, "\n")
cat("Pourcentage de lignes avec NA :", round(nbLignesNA / nbLignesTot * 100, 2), "%\n")

#================================================
# Lecture du fichier complet par morceaux
# et comptage lignes / lignes avec NA
#================================================
fichier_complet <- path.expand("~air/data_sniram/P200901.csv.gz")
taille_bloc <- 250000
nbLignesTot2 <- 0
nbLignesNA2  <- 0
skip <- 1

repeat {
  df <- tryCatch(
    read.csv(gzfile(fichier_complet), header = FALSE, sep = ";",
             skip = skip, nrows = taille_bloc),
    error = function(e) NULL
  )

  if (is.null(df) || nrow(df) == 0) break

  df <- df[, -ncol(df)]
  nbLignesTot2 <- nbLignesTot2 + nrow(df)
  nbLignesNA2  <- nbLignesNA2  + sum(!complete.cases(df))
  skip <- skip + nrow(df)
}

cat("Nombre total de lignes     :", nbLignesTot2, "\n")
cat("Nombre de lignes avec NA   :", nbLignesNA2, "\n")
cat("Pourcentage lignes avec NA :", round(nbLignesNA2 / nbLignesTot2 * 100, 2), "%\n")

#================================================
# Mesure du temps - approche fichiers splittes
#================================================
temps1 <- system.time({
  nbLignesTot <- 0
  nbLignesNA  <- 0
  for (f in fichiers) {
    df <- read.csv(gzfile(f), header = TRUE, sep = ";")
    df <- df[, -ncol(df)]
    nbLignesTot <- nbLignesTot + nrow(df)
    nbLignesNA  <- nbLignesNA  + sum(!complete.cases(df))
  }
})

#================================================
# Mesure du temps - approche fichier complet
#================================================
temps2 <- system.time({
  nbLignesTot2 <- 0
  nbLignesNA2  <- 0
  skip <- 1
  repeat {
    df <- tryCatch(
      read.csv(gzfile(fichier_complet), header = FALSE, sep = ";",
               skip = skip, nrows = taille_bloc),
      error = function(e) NULL
    )
    if (is.null(df) || nrow(df) == 0) break
    df <- df[, -ncol(df)]
    nbLignesTot2 <- nbLignesTot2 + nrow(df)
    nbLignesNA2  <- nbLignesNA2  + sum(!complete.cases(df))
    skip <- skip + nrow(df)
  }
})

cat("Temps approche splittes :", temps1["elapsed"], "secondes\n")
cat("Temps approche complete :", temps2["elapsed"], "secondes\n")

#================================================
# Graphique comparatif des temps
#================================================
pdf("gr01_dureesParMorceaux.pdf")

par(mar = c(5, 6, 4, 2))

barplot(
  c(temps1["elapsed"], temps2["elapsed"]),
  names.arg = c("Fichiers splittes", "Fichier complet"),
  col = c("steelblue", "tomato"),
  ylab = "Temps (secondes)",
  xlab = "Approche de lecture",
  main = "Comparaison des temps de lecture\ndes deux approches",
  ylim = c(0, max(temps1["elapsed"], temps2["elapsed"]) * 1.2),
  border = NA,
  cex.names = 1.1,
  cex.axis = 1.0,
  cex.lab  = 1.1,
  las = 1
)

# Valeurs au dessus des barres
text(
  x = c(0.7, 1.9),
  y = c(temps1["elapsed"], temps2["elapsed"]) + 30,
  labels = paste0(round(c(temps1["elapsed"], temps2["elapsed"])), "s"),
  cex = 1.1,
  font = 2
)

# Ligne de grille
abline(h = seq(0, 1600, 200), col = "grey80", lty = 2)

dev.off()
cat("Graphique gr01_dureesParMorceaux.pdf produit\n")