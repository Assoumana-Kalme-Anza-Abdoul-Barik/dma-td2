#================================================
# Chargement du package parallel
#================================================
library(parallel)

#================================================
# Creation du cluster local (4 instances max)
#================================================
noeuds <- rep(c("node80", "node88", "node146", "node86"), each = 4)
cat("Noeuds utilises :", paste(noeuds, collapse = ", "), "\n")
cl <- makeCluster(noeuds, type = "PSOCK", 
                  rscript = "/usr/bin/Rscript",
                  master = "195.220.111.166",
                  timeout = 60,
                  outfile = "cluster_log.txt")
#================================================
# Chargement des fonctions
#================================================
source("~/DMA/TD2/ana_par_morceaux_fonctions.R")

#================================================
# Liste des fichiers QUANT
#================================================
rep_data    <- path.expand("~air/data_sniram")
fichiers_q  <- dir(rep_data, pattern = "^P200901_QUANT_2_split_[a-z]{2}\\.gz$",
                   full.names = TRUE)
cat("Nombre de fichiers QUANT :", length(fichiers_q), "\n")


#================================================
# Export des variables et fonctions vers le cluster
#================================================
clusterExport(cl, list("fichiers_q"))
invisible(clusterEvalQ(cl, source("~/DMA/TD2/ana_par_morceaux_fonctions.R")))

#================================================
# Calcul des statistiques par morceaux
# avec lapply
#================================================
cat("Debut des calculs...\n")
temps_calc <- system.time({
  resultats <- clusterApplyLB(cl, fichiers_q, function(f) {
    stats_morceau(f)
  })
})
cat("Temps de calcul :", temps_calc["elapsed"], "secondes\n")

#================================================
# Agregation des resultats
#================================================
nbLignesTot  <- sum(sapply(resultats, function(r) r$nbLignes))
nbLignesIncomp <- sum(sapply(resultats, function(r) r$nbNA))
NAparVar     <- Reduce("+", lapply(resultats, function(r) r$NAparVar))
nbLignes     <- sum(sapply(resultats, function(r) r$nbLignesComp))
sval         <- Reduce("+", lapply(resultats, function(r) r$sval))
sval2        <- Reduce("+", lapply(resultats, function(r) r$sval2))
Min          <- Reduce(pmin, lapply(resultats, function(r) r$Min))
Max          <- Reduce(pmax, lapply(resultats, function(r) r$Max))

#================================================
# Calcul des moyennes et variances
#================================================
Moy   <- sval / nbLignes
Varnc <- (sval2 / nbLignes) - Moy^2

#================================================
# Affichage
#================================================
cat("Nombre total de lignes     :", nbLignesTot, "\n")
cat("Nombre de lignes incompletes :", nbLignesIncomp, "\n")
cat("Nombre de lignes completes :", nbLignes, "\n")
cat("Moyennes :\n")
print(Moy)
cat("Variances :\n")
print(Varnc)


#================================================
# Estimation des quantiles par echantillonnage
#================================================
cat("Calcul des quantiles par echantillonnage...\n")
echantillons <- clusterApplyLB(cl, fichiers_q, function(f) {
  echantillon_morceau(f, taux = 0.01)
})

# Agregation des echantillons
ech_tot <- do.call(rbind, echantillons)

Q1est <- apply(ech_tot, 2, quantile, probs = 0.25)
Q2est <- apply(ech_tot, 2, quantile, probs = 0.50)
Q3est <- apply(ech_tot, 2, quantile, probs = 0.75)

cat("Q1 estime :\n") ; print(Q1est)
cat("Mediane estimee :\n") ; print(Q2est)
cat("Q3 estime :\n") ; print(Q3est)

#================================================
# Calcul des moustaches et outliers
#================================================
IQR_est  <- Q3est - Q1est
moustB   <- Q1est - 1.5 * IQR_est
moustH   <- Q3est + 1.5 * IQR_est

# Comptage des outliers par morceau
clusterExport(cl, list("moustB", "moustH"))
resultats_outl <- clusterApplyLB(cl, fichiers_q, function(f) {
  df <- echantillon_morceau(f, taux = 0.01)
  outlB <- sapply(names(moustB), function(var) sum(df[[var]] < moustB[var]))
  outlH <- sapply(names(moustH), function(var) sum(df[[var]] > moustH[var]))
  list(outlB = outlB, outlH = outlH)
})

outlB <- Reduce("+", lapply(resultats_outl, function(r) r$outlB))
outlH <- Reduce("+", lapply(resultats_outl, function(r) r$outlH))

cat("Moustaches basses :\n") ; print(moustB)
cat("Moustaches hautes :\n") ; print(moustH)
cat("Outliers bas :\n")      ; print(outlB)
cat("Outliers hauts :\n")    ; print(outlH)


#================================================
# Calcul de la matrice de covariance
#================================================
cat("Calcul de la matrice de covariance...\n")
resultats_cov <- clusterApplyLB(cl, fichiers_q, function(f) {
  df <- lire_fichier(f)
  df <- df[complete.cases(df), ]
  list(
    n    = nrow(df),
    sval = colSums(df),
    sprod = t(as.matrix(df)) %*% as.matrix(df)
  )
})

n_tot  <- sum(sapply(resultats_cov, function(r) r$n))
sval_c <- Reduce("+", lapply(resultats_cov, function(r) r$sval))
sprod  <- Reduce("+", lapply(resultats_cov, function(r) r$sprod))

moy_c <- sval_c / n_tot
covar <- sprod / n_tot - outer(moy_c, moy_c)

cat("Matrice de covariance :\n")
print(round(covar, 2))


#================================================
# Graphiques boxplots par variable
#================================================
vars <- names(Moy)

for (i in seq_along(vars)) {
  var <- vars[i]
  nom_pdf <- sprintf("gr02_bxp%d_serie.pdf", i)
  pdf(nom_pdf)
  par(mar = c(7, 6, 8, 2))

  # Construction manuelle du boxplot avec bxp
  bp <- list(
    stats = matrix(c(moustB[var], Q1est[var], Q2est[var], Q3est[var], moustH[var]),
                   ncol = 1),
    n     = nbLignes,
    out   = numeric(0),
    group = numeric(0),
    names = var
  )
  bxp(bp, main = "",
    ylab = "Valeur", col = "steelblue", border = "navy")
  mtext(paste("Boxplot -", var), side = 3, line = 6, cex = 1.2, font = 2)

  # Informations additionnelles
  mtext(paste("Moyenne :", round(Moy[var], 2)), side = 3, line = 4, cex = 0.9)
  mtext(paste("Ecart-type :", round(sqrt(Varnc[var]), 2)), side = 3, line = 3, cex = 0.9)
  mtext(paste("Min :", round(Min[var], 2), "| Max :", round(Max[var], 2)),
        side = 1, line = 5, cex = 0.8)
  mtext(paste("NA :", NAparVar[var], "| OutlB :", outlB[var], "| OutlH :", outlH[var]),
        side = 1, line = 6, cex = 0.8)

  dev.off()
  cat("Graphique", nom_pdf, "produit\n")
}


#================================================
# Matrice de correlation et valeurs propres
#================================================
# Calcul de la matrice de correlation a partir de covar
ecarts_types <- sqrt(diag(covar))
corr <- covar / outer(ecarts_types, ecarts_types)

# Valeurs propres triees par ordre decroissant
vp <- sort(eigen(corr)$values, decreasing = TRUE)

# Graphique
pdf("gr03_corr_vp_serie.pdf")
par(mar = c(5, 6, 6, 2))
barplot(
  vp,
  names.arg = paste0("VP", seq_along(vp)),
  col       = "steelblue",
  border    = "navy",
  main      = "Valeurs propres de la matrice de correlation",
  ylab      = "Valeur propre",
  xlab      = "Composantes",
  las       = 1
)
abline(h = 1, col = "red", lty = 2)
mtext("Seuil = 1 (regle de Kaiser)", side = 1, line = 4, cex = 0.8, col = "red")
dev.off()
cat("Graphique gr03_corr_vp_serie.pdf produit\n")


#================================================
# Liberation du cluster
#================================================
stopCluster(cl)
cat("Cluster libere\n")