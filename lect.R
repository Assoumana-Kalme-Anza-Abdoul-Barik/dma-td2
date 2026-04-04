# ======================================================
# DÉFINITION DU VECTEUR
# ======================================================
# Liste les fichiers P200901_split_...gz
fichiers <- dir(path = "~/air/data_sniram", 
                pattern = "^P200901_split_.{3}\\.gz$")
                
# ======================================================
# DÉCOMPTE DES ÉLÉMENTS
# ======================================================
# Affiche le nombre de fichiers capturés dans le vecteur
print(length(fichiers))
