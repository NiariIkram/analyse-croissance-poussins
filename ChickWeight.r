# -------------------------------
# Chargement et aperçu des données
# -------------------------------


# chickweight :Il contient les poids (g) 
#              de plusieurs poussins (1 -> 50 )
#              dans le temps (jours) 
#              et selon différents régimes (1 -> 4)


data(ChickWeight)          # Charger le jeu de données
head(ChickWeight)          # Afficher les premières lignes
summary(ChickWeight)       # Résumé statistique global
                           # (min, max, médiane, moyenne, quartiles ....)




# -------------------------------
# 1 - Analyse descriptive
# -------------------------------

str(ChickWeight)           # Structure du data frame
dim(ChickWeight)           # Dimensions (lignes x colonnes) -> (578 x 4)

# Moyenne et écart-type des colonnes numériques
apply(ChickWeight[, sapply(ChickWeight, is.numeric)], 2, mean)  # moyenne (ce qu'on a deja vu sur summary  )
apply(ChickWeight[, sapply(ChickWeight, is.numeric)], 2, sd)    # ecart-type

             # sapply(ChickWeight, is.numeric) → détecte les colonnes numériques ->> ChickWeight[, c(TRUE, TRUE, FALSE, FALSE)]
             # ChickWeight[, ...] → sélectionne uniquement ces colonnes
             # apply(..., 2, mean) → calcule la moyenne de chaque colonne
             # apply(..., 2, sd) → calcule l’écart-type de chaque colonne



# Comptage des niveaux pour les facteurs
table(ChickWeight$Chick)     # compte combien de fois chaque poussin a été mesuré (mn asghar l akbar)
table(ChickWeight$Diet)      # compte combien de mesures sont faites pour chaque régime
table(ChickWeight$Time)      # compte combien de mesures ont été prises à chaque jour. 




# -------------------------------
# 2 - Courbes individuelles
# -------------------------------


# Exemple pour le poussin numéro 1
chick1 <- ChickWeight[ChickWeight$Chick == 1, ]
plot(chick1$Time, chick1$weight, type="o", col="blue",    
     xlab="Temps (jours)", ylab="Poids (g)",
     main="Évolution du poids d'un poussin")







# --------------------------------------------------
# 3 -  Ajouter le poids moyen par temps - MeanWeight
# --------------------------------------------------

# Calcul du poids moyen par temps
mean_by_time <- tapply(ChickWeight$weight, ChickWeight$Time, mean)         # du jour 0 au jour  21
mean_by_time

# Ajouter cette moyenne à chaque ligne
ChickWeight$MeanWeight <- mean_by_time[as.character(ChickWeight$Time)]     # voir sur le tableau 

typeof(ChickWeight$MeanWeight)





# ---------------------------------------
# 4 - Courbe du poids moyen avec IC à 95%
# ---------------------------------------

             # Calcul de l'écart-type et erreur standard par temps

# calculer l’écart-type du poids pour chaque temps 
sd_by_time <- tapply(ChickWeight$weight, ChickWeight$Time, sd)
sd_by_time
# savoir combien de poussins ont été mesurés à chaque temps
n_by_time <- tapply(ChickWeight$weight, ChickWeight$Time, length)
n_by_time
# calculer l’erreur standard (SE) pour chaque temps
se_by_time <- sd_by_time / sqrt(n_by_time)
se_by_time






# Calcul de l'intervalle de confiance
lower <- mean_by_time - 1.96 * se_by_time   # limite inférieure de l’intervalle à 95 %
upper <- mean_by_time + 1.96 * se_by_time   # sup
upper




# Tracer la courbe moyenne
plot(names(mean_by_time), mean_by_time, type="o", col="red",       # les noms des groupes, ici les temps (jours) (les x)
     ylim = range(c(lower, upper)),                                # ylim = limites de l’axe vertical
     xlab="Temps (jours)", ylab="Poids moyen (g)",
     main="Poids moyen des poussins avec intervalle de confiance")

# 40.7 ________ 239.58273 



# BUT DE REV 
# À tester 
# polygon(c(names(mean_by_time), names(mean_by_time)),
#  c(upper, lower),
#        col=rgb(0,0,1,0.2), border=NA)


# Ajouter la bande de confiance
polygon(c(names(mean_by_time), rev(names(mean_by_time))),
        c(upper, rev(lower)),
        col=rgb(1,0,0,0.2), border=NA)  
                           # rouge avec transparence de 0.2 (donc très clair)
                           # Supprime le contour noir de la forme



# La première moitié : les points du haut (upper), de gauche à droite
#La deuxième moitié : les points du bas (lower), en sens inverse (droite → gauche), revenir au jour 0





# Ajouter la courbe moyenne par-dessus
lines(names(mean_by_time), mean_by_time, col="red", lwd=2)
                          # “line width”, épaisseur de la ligne (plus visible)



# On obtient : 
#              Une bande rouge pâle (IC 95%) → incertitude de la moyenne
#              Une ligne rouge épaisse → moyenne du poids au cours du temps













# -------------------------------------------------
#  travail perso : Toutes les courbes individuelles
# -------------------------------------------------

# Couleurs pour chaque poussin
chicks <- unique(ChickWeight$Chick)    # 50 poussins
colors <- rainbow(length(chicks))      # Crée autant de couleurs que de poussins avec la fonction rainbow() 

plot(1, type="n", xlim=c(0, max(ChickWeight$Time)), ylim=c(min(ChickWeight$weight), max(ChickWeight$weight)),
     xlab="Temps (jours)", ylab="Poids (g)",
     main="Évolution individuelle des poussins")

for (i in 1:length(chicks)) {
  chick_data <- ChickWeight[ChickWeight$Chick == chicks[i], ]
  lines(chick_data$Time, chick_data$weight, col=ChickWeight[ChickWeight$Chick == chicks[i], 4], type="o")
}

# Ajouter la courbe moyenne par-dessus
lines(names(mean_by_time), mean_by_time, col="black", lwd=3)















# Format : rgb(rouge, vert, bleu, transparence) avec chaque valeur entre 0 et 1.

