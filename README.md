# Moteurs de Formule 1 (1995–2025)
Analyse statistique sous R de l'évolution des moteurs de Formule 1 à travers trois ères réglementaires :
- **V10 atmosphérique (1995–2005)**
- **V8 atmosphérique (2006–2013)**
- **V6 turbo-hybride (2014–2025)**
## Contenu du dépôt
- `code.R` : script principal d'analyse (collecte web, test du χ², vitesse, indice HHI).
- `datawrapper_fiabilite.csv` : données d'abandons mécaniques utilisées pour gener des figures pour le poster
- `datawrapper_vitesse.csv` : données de chronos et vitesses moyennes (Monza, Silverstone, Spa-Francorchamps, Suzuka, Monaco) utilisée our gener des figures pour le poster
- `datawrapper_dominance.csv` : parts de victoires par motoriste et indice HHI utilisée our gener des figures pour le poster

## Méthodologie
- **Fiabilité** : test d'indépendance du χ² entre ère moteur et abandons mécaniques
- **Vitesse** : conversion des temps de tour en km/h via v = 3,6 * L_m / t_s
- **Dominance** : calcul de l'indice de concentration HHI

## Source & outils
- Données extraites par web scraping depuis `formula1.com'
- Collecte / parsing web : rvest, httr, xml2
- Manipulation et nettoyage : dplyr, tidyr, stringr, purrr, tibble
- Visualisation : ggplot2