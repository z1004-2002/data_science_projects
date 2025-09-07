# I. analyse et traitement des données
# il y a 4 chose à faire
#   1. transformation des variables
#   2. analyse des valeurs manquantes
#   3. traitement des données aberrantes
#   4. Description des données

chemin <- "/home/zogning-abel/Desktop/Projet/data/kmeans"
base_publication <- read.csv(paste0(chemin, "/Live.csv"))

head(base_publication)

# 1 - transformation des variables

# pour avoir l'ensemble des types de variables
str(base_publication)
# supprimer les colonne qui ne sont pas utiles
base_publication <- base_publication |> 
    dplyr::select(-c("Column1", "Column2", "Column3", "Column4","status_published"))

# faire le résumé rapide des données
summary(base_publication)

# 2 - analyse des données manquantes
# fonction pour avoir le pourcentage des valeurs manquantes par variable

proportion_valeur_manquante <- function(data){
    # calcule le nombre de valeur manquante par colonne
    nb_valeur_manquante <- sapply(data, function(x) sum(is.na(x)))
    # calcule le pourcentage de valeur manquante par colonne
    proportion <- (nb_valeur_manquante / nrow(data))

    # creation d'un data frame pour afficher les résultats
    resultat <- data.frame(Nombre = nb_valeur_manquante, Proportion = proportion)
    
    return(resultat)
}

resultat = proportion_valeur_manquante(base_publication)
print(resultat)

## DEcouverte de VIM

if(!require(VIM)) install.packages("VIM")
library(VIM)
aggr(base_publication,col=c('navyblue','yellow'),
     numbers=TRUE, sortVars=TRUE,
     labels=names(base_publication), cex.axis=.7,
     gap=3, ylab=c("Histogramme des valeurs manquantes","Pattern"))

# 3 et 4 - Analyse des outliers et description des données
# pour les variables qualitatives

library(ggplot2)

type_status_table <- table(base_publication$status_type)
#converison en dataframe pour la visualisation 
type_status_df <- as.data.frame(type_status_table)
# renommer les colonnes
names(type_status_df) <- c("status_type", "Count")

# ajouter une colonne proportion
type_status_df$Proportion <- type_status_df$Count / sum(type_status_df$Count)

#création du diagramme en bar
ggplot(type_status_df, aes(x = status_type, y = Count, fill = status_type)) +
    geom_bar(stat = "identity") +
    geom_text(aes(label = paste(round(Proportion * 100), "%")), vjust=-0.5 )+
    labs(title = "Distribution on status type",
         x = "Status type",
         y = "Number") +
    theme_minimal() +
    scale_fill_brewer(palette = "Pastel1")

# pour les variables quantitatives

# il y a 2 graphique à mettre en place
#   1. boxplot
#   2. histogramme

if(!require(ggplot2)) install.packages("ggplot2")
library(ggplot2)

# identifier les variables quantitatives
quantitative_vars <- colnames(base_publication)[-c(1, 2)]

# creer un histogramme pour chaque variable quantitative
for (var in quantitative_vars) {
   if (is.numeric(base_publication[[var]])) {
      print(
        ggplot(base_publication, aes(x= .data[[var]])) +
        geom_histogram(binwidth = 30, fill="blue", color="black") +
        labs(title = paste("Histogram of", var),
             x = var,
             y = "Frequency") 
      )
   }else {
      message(paste(var, "is not numeric and will be skipped."))
   }
}

# create a boxplot for each quantitative variable

for (var in quantitative_vars) {
      if (is.numeric(base_publication[[var]])) {
      print(
        ggplot(base_publication, aes(x= factor(1), y = .data[[var]])) +
        geom_boxplot(fill="skyblue", color="darkblue")+
        theme_minimal()+
        labs(title = paste("Boxplot of", var),
             x = "",
             y = var) 
      )
   }else {
      message(paste(var, "is not numeric and will be skipped."))
   }
}

# on a énormément de valeur extreme
library(psych)
describe(base_publication[,quantitative_vars])
# la médiane est éloigné de la moyenne ()

# Etape 2 : Relations entre les différentes variables
## 1 . Nuage de points
## 2 . heatmap de corrélation
## 3 . Analyser la relation entre les variables qualitatives et quantitatives

if(!require(GGally)) install.packages("GGally")
library("GGally")

base_anal = base_publication[,-1]# remove base identity
plot(base_anal)

## heatmap de corrélation
if(!require(ggplot2)) install.packages("gglot2")
if(!require(reshape2)) install.packages("reshape2")

library(ggplot2)
library(reshape2)
base_quanti = base_publication[,-c(1,2)]
matrice_correlation = cor(base_quanti,use="complete.obs")

melt_corma = melt(matrice_correlation)

ggplot(data = melt_corma, aes(Var2, Var1, fill=value))+
    geom_tile(color="white")+
    geom_text(aes(label = round(value,2)), vjust=1,size = 3)+
    scale_fill_gradient2(low = "blue", high = "red",mid = "white",
    midpoint = 0, limit=c(-1,1), space="Lab", name="Pearson Correlation")+
    theme_minimal()+
    theme(axis.text.x = element_text(angle = 45, vjust = 1,size = 12, hjust = 1),axis.title.y = element_text(size = 12))+
    coord_fixed()

# relation entre variables qualitative et quentitative
for(col in quantitative_vars){
    p = ggplot(base_publication, aes(x = status_type, y = .data[[col]], fill=status_type)) +
    geom_boxplot(alpha = 0.7)+
    scale_fill_brewer(palette = "Set1")+
    labs(title=paste("Box_ plot of ", col, "per status type"), x = "Status Type", y=col)+
    theme_minimal()+
    theme(axis.title.x = element_text(angle = 45, hjust = 1),plot.title = element_text(hjust = 0.5))

    print(p)
}

# Effectuer le test de Willcoxon pour chaque variable quantitative pas rapport à une variable qualitative

resultats_tests = list()
for(col in quantitative_vars){
    # exécution du test de Kruskal-Wallis
    test = kruskal.test(as.formula(paste(col, '~ status_type')), data=base_publication)

    # Stocker la statistique de test et la p-valeur
    resultats_tests[[col]] = c(statistic=test$statistic, p.value=test$p.value)
}

# convertir la liste des résultats en dataframe 
resultats_df = as.data.frame(t(sapply(resultats_tests,c)))

# Nommer les colonnes et les lignes du dataframe
colnames(resultats_df) = c("statistic", "p.value")
rownames(resultats_df) = quantitative_vars

resultats_df
## on peut conclure que les resultats sont statistiquements significatifs
# on peut donc conclure que les vidéos ont plus de coeur que d'autre

# Partie 3: Analyse sur le plan multivarié(ACP)
## choix du nombre d'axe et l'interprétation du nombre d'axe

# 1 choix du nombre d'axe(FactoMineR)
if(!require(FactoMineR)) install.packages("FactoMineR")
if(!require(factoextra)) install.packages("factoextra")
library(factoextra)
library(FactoMineR)

base_quanti = base_publication[,-c(1,2)]

status_type = base_publication$status_type

base_quanti_norm = scale(base_quanti)
acp = PCA(base_quanti_norm, graph = FALSE)
fviz_eig(acp)

# projection sur les 3 axe factorielles
fviz_pca_var(acp, col.var = "contrib", repel=TRUE) # colorer par contribution
fviz_pca_var(acp, col.var = "cos2", repel = TRUE)

# plus une variable est proche du cercle, plus elle et bien représenté
# 3 groupes se dégage de l'ACP 
# pour valider ce groupe, 

# Etape 4 : Determiner le nombres de cluster pertinants.
if(!require(cluster)) install.packages("cluster")
if(!require(factoextra)) install.packages("factoextra")
library(factoextra)
library(cluster)
# - approche du coude
fviz_nbclust(base_quanti_norm,kmeans,method = "wss")+
    geom_vline(xintercept = 4, lintype=2)+
    labs(
        x = "Nombre de Clusters",
        y = "Somme des Carrées Intra-Cluster (WSS)"
    )+theme_minimal()


# - approche de silhouette (mes methode de clustering sont basé sur les distances, donc il faut normaliser)

if(!require(purrr)) install.packages("purrr")
library(purrr)

avg_sil = function(k){
    km.res = kmeans(base_quanti_norm, centers = k, nstart = 25)
    ss = silhouette(km.res$cluster, dist(base_quanti_norm))
    mean(ss[,3])
}

k.values = 2:15

avg_sil_values = map_dbl(k.values,avg_sil)

plot(k.values,avg_sil_values,
    type="b", pch = 19, frame=FALSE,
    xlab = "Nombre de clusters K",
    ylab = "Silhouette"
)

fviz_nbclust(base_quanti_norm, kmeans, method = "silhouette")+
labs(title = "Determine the optimal number of cluster by the silhouette method",
    x = "Nbr of clusters",
    y="Average width of the silhouette"
    )+
    theme_minimal()

set.seed(123) # pour la reproductibilité
kmeans_result = kmeans(base_quanti_norm, centers = 4, nstart = 25)
fviz_cluster(kmeans_result, data = base_quanti_norm)

set.seed(123)
k2 = kmeans(base_quanti_norm, centers = 2, nstart = 25)
k3 = kmeans(base_quanti_norm, centers = 3, nstart = 25)
k5 = kmeans(base_quanti_norm, centers = 5, nstart = 25)

p1 = fviz_cluster(k2, data = base_quanti_norm)
p2 = fviz_cluster(k3, data = base_quanti_norm)
p3 = fviz_cluster(kmeans_result, data = base_quanti_norm)
p4 = fviz_cluster(k5, data = base_quanti_norm)

library(gridExtra)
grid.arrange(p1,p2,p3,p4)

# Etape 5: Interprétation des résultats

# ajouter la colone cluster à base_publication / kmeans_result peut être changé
base_publication$cluster = factor(k3$cluster)

# quel est la relation entre un cluster et toute les autres variables
#est ce qu'il y a une variable qui explique le mieux un cluster données ?

for(col in quantitative_vars){
    p = ggplot(base_publication, aes(x = cluster, y =.data[[col]], fill=cluster))+
    geom_boxplot()+
    scale_fill_brewer(palette = "Set1")+
    labs(title = paste("Boxplot of ", col, "per cluster"), x = "Cluster", y = col)+
    theme_minimal()+
    theme(axis.text.x = element_text(angle=45,hjust = 1),
    plot.title = element_text(hjust = 0.5))
    print(p)
}

# repatition de type de publication par cluster

ggplot(base_publication, aes(x=factor(cluster),fill=status_type))+
geom_bar(position = "dodge")+
scale_fill_brewer(palette = "Set1")+
labs(title = "Number of status per cluster", x = "Cluster", y="Number of status")+
theme_minimal()+
theme(axis.text.x = element_text(angle = 45, hjust = 1))

library(dplyr)

base_groupe = base_publication |>
group_by(cluster,status_type)|>
summarise(count=n(),.groups = "drop") |>
group_by(cluster) |>
mutate(freq=count/sum(count))|>
ungroup()

base_groupe

ggplot(base_groupe, aes(x=factor(cluster), y=freq, fill=status_type))+
geom_bar(stat="identity", position = "fill")+
geom_text(aes(label=scales::percent(freq, accuracy=1)), 
position = position_fill(vjust = 0.5), 
size=3, 
color="black")+
scale_fill_brewer(palette = "Set1")+
labs(title = "Propostionnal distribution of status type per cluster", x="Cluster", y="Proportion (%)")+
theme_minimal()+
theme(axis.text.x = element_text(angle = 45, hjust = 1))
