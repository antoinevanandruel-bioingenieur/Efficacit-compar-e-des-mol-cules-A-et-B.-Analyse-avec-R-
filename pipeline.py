# 1. Chargement du package pour les graphiques
library(ggplot2)

# 2. Création d'un jeu de données pharma fictif (50 patients)
set.seed(42) # Permet de bloquer le hasard pour avoir les mêmes résultats
donnees_pharma <- data.frame(
  Patient_ID = 1:50,
  Traitement = rep(c("Molecule_A", "Molecule_B"), each = 25),
  Baisse_Tension = c(rnorm(25, mean = 15, sd = 4), rnorm(25, mean = 22, sd = 5)),
  Maux_de_Tete = sample(c("Oui", "Non"), 50, replace = TRUE, prob = c(0.3, 0.7))
)

# 3. Aperçu des premières lignes du projet
print("--- APERÇU DES DONNÉES ---")
print(head(donnees_pharma))

# 4. Analyse descriptive : Moyenne de baisse de tension par molécule
print("--- BAISSE MOYENNE DE TENSION ---")
print(aggregate(Baisse_Tension ~ Traitement, data = donnees_pharma, FUN = mean))

# 5. Test statistique (Test de Student)
# On vérifie si la Molécule B est VRAIMENT plus efficace que la A (p-value < 0.05)
print("--- TEST STATISTIQUE ---")
test_stat <- t.test(Baisse_Tension ~ Traitement, data = donnees_pharma)
print(test_stat)

# 6. Création d'un beau graphique (Boxplot) pour le rapport de recherche
ggplot(donnees_pharma, aes(x = Traitement, y = Baisse_Tension, fill = Traitement)) +
  geom_boxplot(alpha = 0.7) +
  geom_jitter(width = 0.1, size = 2, aes(color = Maux_de_Tete)) +
  labs(
    title = "Efficacité comparée des Molécules A et B",
    subtitle = "Analyse de la baisse de la tension artérielle et effets secondaires",
    x = "Traitement administré",
    y = "Baisse de la tension (mmHg)",
    color = "Maux de tête ?"
  ) +
  theme_minimal() +
  scale_fill_manual(values = c("#3498db", "#2ecc71"))
