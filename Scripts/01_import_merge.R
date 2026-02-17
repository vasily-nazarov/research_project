a<-read_excel("/Users/vasily/Desktop/R/Methodes_quanti/Données/extraction_donnees.xlsx")
base_complete<-merge(x=a,
                     y=b,
                     by.x="Coll1",
                     by.y="Libelle_etab",
                     all.x=T)