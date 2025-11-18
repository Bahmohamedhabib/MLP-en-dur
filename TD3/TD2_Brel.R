#vider la mémoire
rm(list=ls())
library(XML)
#charger le document
document <- htmlParse(file="brel-vesoul.html")
print(class(document))
print(document)
#Exploration arborescente du document
#récupération de la racine du document
racine <- xmlRoot(document)
print(racine)
#le noeud body
b2 <- racine[["body"]]
print(b2)
#décomposition en paragraphes
#à la recherche de la balise <p>
textes <- xpathApply(b2,path="p",xmlValue)
print(textes)
#transformer en vecteur
vec.textes <- unlist(textes)
print(vec.textes)
#nettoyage
docs <- gsub("\r\n"," ",vec.textes)
print(docs)
#package tm
library(tm)
#transf. en VectorSource
vsdocs <- VectorSource(docs)
print(class(vsdocs))
#attributs
print(attributes(vsdocs))
#contenu de la source
print(vsdocs$content)
#du 2nd paragraphe
print(vsdocs$content[2])
#corpus
corpus <- Corpus(vsdocs)
print(class(corpus))
#attributs
print(attributes(corpus))
#contenu
print(corpus$content[3])
#passer en minuscule et retirer les ponctuations
#des warnings peuvent apparaître mais tout va bien
corpus <- tm_map(corpus,content_transformer(tolower))
corpus <- tm_map(corpus,removePunctuation)
#contenu
print(corpus$content[3])
#construction de mdt1
mdt1 <- DocumentTermMatrix(corpus)
print(class(mdt1))
print(mdt1)
#liste des termes
print(mdt1$dimnames$Terms)
#termes qui apparaissent au moins 20 fois
#dans l'ensemble des documents
findFreqTerms(mdt1,lowfreq=20)
#termes corrélés
findAssocs(mdt1,"mere",0.99)
#matrice
M1 <- as.matrix(mdt1)
print(dim(M1))
#liste des termes
print(colnames(M1))
#fréquence de chaque terme
freq <- apply(M1,2,sum)#ou bien colSums(M1)
print(sort(freq,decreasing=TRUE)[1:20])
#nuage de 20 mots les plus fréquents
library(wordcloud)
wordcloud(names(freq),freq,min.freq=1,max.words=20,colors=brewer.pal(8,"Dark2"))
#liste des termes dans le 3e document
print(sort(colnames(M1)[which(M1[3,]>0)]))
#vérification
print(termFreq(corpus$content[[3]]))
#les plus fréquemment utilisé
max_freq <- max(termFreq(corpus$content[[3]]))
print(which(termFreq(corpus$content[[3]]) == max_freq))
#matrice de distance
d1 <- dist(M1,method="euclidian")
print(d1)
##multidimensional scaling
mds <- cmdscale(d1,eig=T,k=2)
print(mds)
#proportion de variance expliquée
prop.var <- cumsum(mds$eig)/sum(mds$eig) * 100
print(prop.var)
#nuage de points dans le plan factoriel
plot(mds$points[,1],mds$points[,2],type="n")
text(mds$points[,1],mds$points[,2],labels=1:7)
#CAH sur les documents - méthode de Ward
cah.ward <- hclust(d1,method="ward.D2")
plot(cah.ward)
#réalisation d'une AFC
library(FactoMineR)
afc <- CA(M1,ncp=2,graph=FALSE)
#graphique en rajoutant du bruit pour éviter les chevauchements
plot(afc$col$coord[,1],afc$col$coord[,2],type="n")
abline(h=0,v=0)
text(afc$col$coord[,1],jitter(afc$col$coord[,2],500),labels=rownames(afc$col$coord),col="red",cex=0.75)
text(afc$row$coord[,1],afc$row$coord[,2],labels=rownames(afc$row$coord),col="blue")
