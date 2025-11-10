################################################################################
# SAE - Mise en oeuvre d'une enquête  
# Auteurs : Groupe 7 
# Date : 09/12/2024
# Données : Questionnaire réalisée au sein des lycéens
# Source :
################################################################################

# ---- Chargement des données ----#

readLines(con = '../Data/Enquête-Groupe_08.csv',
          n = 5)

dataset = read.csv(file = '../Data/Enquête-Groupe_08.csv',
                     encoding = "UTF-8",
                     header = TRUE,
                     sep = ";",
                     quote = "\"")
str(dataset)

# Modification du type des variables de certaines colonnes du tableau dataset

within(dataset,{
  Sexe = as.factor(Sexe);
  Niveau = as.factor(Niveau);
  Filière = as.factor(Filière);
  Importance = as.factor(Importance);
  Education = as.factor(Education);
  Médias_lycéens = as.factor(Médias_lycéens);
  Accès_gratuit = as.factor(Accès_gratuit);
  Médias_Télévision = as.factor(Médias_Télévision);
  Médias_Radio = as.factor(Médias_Radio);
  Médias_Journaux = as.factor(Médias_Journaux);
  Médias_Magazines = as.factor(Médias_Magazines);
  Médias_Internet = as.factor(Médias_Internet);
  Médias_Réseaux = as.factor(Médias_Réseaux);
  Actualité = as.factor(Actualité);
  Enrichissement = as.factor(Enrichissement);
  Nouvelle_génération = as.factor(Nouvelle_génération);
  Impact = as.factor(Impact)
  }) -> dataset

str(dataset)

# Edition de la répartition de certaines colonnes

levels(dataset$Sexe) <- c("Fille", "Garçon")
levels(dataset$Niveau) <- c("Seconde", "Première", "Terminale")
levels(dataset$Filière) <- c("Scientifique", "Littérature", "Economique", "Sciences sociales",
                             "Santé", "Technologique", "Autre")
levels(dataset$Importance) <- c("Pas du tout importante", "Peu importante", "Assez importante",
                               "Très importante")
levels(dataset$Education) <- c("Oui", "Non")
levels(dataset$Médias_lycéens) <- c("Pas du tout", "Peu", "Beaucoup", "Enormément")
levels(dataset$Accès_gratuit) <- c("Oui", "Non")
levels(dataset$Médias_Télévision) <- c("Oui", "Non")
levels(dataset$Médias_Radio) <- c("Oui", "Non")
levels(dataset$Médias_Journaux) <- c("Oui", "Non")
levels(dataset$Médias_Magazines) <- c("Oui", "Non")
levels(dataset$Médias_Internet) <- c("Oui", "Non")
levels(dataset$Médias_Réseaux) <- c("Oui", "Non")
levels(dataset$Actualité) <- c("Politique", "Economie", "Culture", "Sport", "Technologie",
                               "Environnement", "Autre")
levels(dataset$Enrichissement) <- c("Des cours en lignes et des tutoriels",
                                    "L'accès à des magazines éducatifs variés",
                                    "La collaboration entre entre élèves via des plateformes numériques")
levels(dataset$Nouvelle_génération) <- c("Oui", "Non")




head(dataset)

########################################################################
# ---- Analyse des données -----#

## On s'intresse l'influence des médias au selon  les lycéens  

table1 = sort(round(100*prop.table(table(dataset$Importance)),2),
              decreasing = TRUE)
# visualisation de table1
head(table1)

# Diagramme a barre horizontal de l'influence des medias au sein ses lycéens 

par(mar = c(5,10.4,4.1,2.1))
graph1 = barplot(rev(table1),
                 horiz = TRUE,
                 las = 1,
                 col= "skyblue",
                 xlim = c(0,70),
                 main = "Importance  des médias selon les lycéens",
                 xlab = "Pourcentage")
text(rev(table1)- 5,
     graph1,
     labels = paste0(rev(table1),"%"),
     cex = 1)
par(mar = c(5.1,4.1,4.1,2.1))

# A present , nous allons voir le niveau de sensibilisation des médias selon
# les lycéens 

# Création de la table contenant le niveau d'influence 
niv_sensib  = as.data.frame(table(dataset$Médias_lycéens))

colnames(niv_sensib) = c("Niveau de sensibilisation des médias pur les lycéens","Effectif")



#########################

table2 = with(dataset,table(Sexe,Actualité))
names(dimnames(table2)) = c("Sexe","Type d'actualité")
print(table2)
# Diagramme à barres juxtaposées 
barplot(t(table2),beside=TRUE,
        col=c("lightblue","pink3","blue","red","green","black","yellow"),
        ylim = c(0,35),
        ylab="Pourcentage d'élèves")
legend("topleft",col=c("lightblue","pink3","blue","red","green","black","yellow"),
       legend=c("Politique","Economie", "Culture","Sport","Technologie","Environnement","Autre"),
       bty="n",pch=19)
# Distribution jointe
freq1 = round(100*prop.table(table2),2)
print(freq1)

# Distributions marginales
Total=sum
freq2 = addmargins(freq1,FUN=Total,quiet=TRUE)
print(freq2)

# Profils-lignes
rows = round(100*prop.table(freq1,margin=1),2)
Total = sum
addmargins(rows,margin=2,FUN=Total,quiet=TRUE)

# Profils-colonnes
cols = round(100*prop.table(freq1,margin=2),2)
Total = sum
addmargins(cols,margin=1,FUN=Total,quiet=TRUE)

# Calculer les pourcentages
pourcentages <- t(rows) / rowSums(t(rows)) * 100
# Diagramme à barres juxtaposées 
barplot(t(rows),beside=TRUE,
        col=c("lightblue","pink3","blue","red","green","black","yellow"),
        ylim = c(0,100),
        ylab="Pourcentage",
        xlab = "Sexe")
legend("topleft",col=c("lightblue","pink3","blue","red","green","black","yellow"),
       legend=c("Politique","Economie", "Culture","Sport","Technologie","Environnement","Autre"),
       bty="n",pch=19)





