#vider la mémoire
rm(list=ls())

#répertoire de travail
#setwd("...")

#package XML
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

#transf. en VectorSource.... à vous la suite....
....


vsdocs<-VectorSource(docs)
print(vsdocs)
attributes(vsdocs)
print(vsdocs[2])


corpus<-Corpus(vsdocs)
print(class(corpus))


texte1<-content(corpus[[3]])
print(texte1)


#A l’aide de la commande tm_map(), passez : (a) les caractères en minuscule et (b) retirez 
#les ponctuations. Remettez le résultat dans corpus. Affichez de nouveau le 3ème paragraphe,


corpus<-tm_map(corpus,content_transformer(tolower))
corpus<-tm_map(corpus,removePunctuation)


print(corpus$content[3])

#B. Matrice documents-termes - Version 1

#reponse question 6B

mdtl <-  DocumentTermMatrix(corpus)
class(mdtl)
print(mdtl)

print(mdtl$dimnames)
print(mdtl$i)

freq<-findFreqTerms(mdtl,20)

print(freq)

findAssocs(mdtl,"mere",0.99)


M1<-as.matrix(mdtl)
dim(M1)
termdic <- colnames(M1)
print(termdic)


M_freq = colSums(M1)/sum(M1)

print(M_freq)


print(sort(M_freq,decreasing = TRUE)[1:20])

install.packages("wordcloud")


library(wordcloud)

wordcloud(names(M_freq),M_freq,min.freq = 1,max.words = 20,colors = brewer.pal(8,"Dark2"))


#terme utilise dans le 3 document

print(M1[3])
