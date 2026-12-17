# setwd(dirname(rstudioapi::getActiveDocumentContext()$path))
library(vegnasis)
#set working directory to folder where this R file is saved
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))

pow.names <- read.table("C:/scripts/processworldflora/pow/wcvp_taxon.csv", sep="|", header=TRUE, quote = "", fill=TRUE, encoding = "UTF-8")
pow.geo <- read.table("C:/scripts/processworldflora/pow/wcvp_distribution.csv", sep="|", header=TRUE, quote = "", fill=TRUE, encoding = "UTF-8")

pow <- pow.names |> mutate(taxon = scientfiicname, author = scientfiicnameauthorship, status=taxonomicstatus, rank = taxonrank, family = family, id = taxonid, acc = acceptednameusageid) |> subset(select = c(taxon,author,status,rank,family,id,acc))
pow.gen <- pow |> subset(rank %in% 'Genus')
pow.gen <- pow.gen |> group_by(taxon) |> mutate(count1 = length(taxon)) |> group_by(status, taxon) |> mutate(count2 = length(taxon)) |> ungroup()

pow.gen <- pow.gen |>
  mutate(choose = case_when(
    count1 %in% 1 ~ 1,
    count2 %in% 1 & status %in% 'Accepted' ~ 1,
    TRUE ~ 0)) |> group_by(taxon) |> mutate(maxchoose = max(choose),
                                            choose=case_when(maxchoose %in% 0 & count2 %in% 1 & status %in% 'Accepted' ~ 1,
                                                             TRUE ~ choose)) |> ungroup()
pow.gen <- pow.gen |> subset(!status %in% c('Illegitimate','Invalid') & choose %in% 1)


#New apg

apgV <- read.csv('proto-apgV.csv', header=F, encoding = "latin1")
colnames(apgV) <- 'apg'
apgV$ID <- 1:nrow(apgV)
apgV <- apgV |> mutate(apg = ifelse(grepl('unplaced to order',apg),'check.ales',apg))
apgV <- apgV |> mutate(taxon = str_split_i(apg, "\\s",1))
apgV <- apgV |> mutate(taxon = str_remove_all(taxon, "[^A-z]"))

apgV <- apgV |> mutate(order2026 = ifelse(grepl('ales$',taxon),taxon,NA))
apgord <- subset(apgV, !is.na(order2026), select = c(ID, order2026))
for(i in 1:nrow(apgord)){
  thisid <- apgord[i,]$ID
  thisorder <- apgord[i,]$order2026
  if(thisid == max(apgord$ID)){
    apgV <- apgV |> mutate(order2026 = ifelse(ID >= thisid, thisorder,order2026))
  }else{
    nextid <- apgord[i+1,]$ID
    apgV <- apgV |> mutate(order2026 = ifelse(ID >= thisid & ID < nextid, thisorder,order2026))
  }
}
apgV <- apgV |> mutate(family = ifelse(grepl('ceae$',taxon), taxon, NA)) |> subset(!is.na(family), select = c(ID, order2026, family))
apgV <- apgV |> mutate(order2026 = case_when(family %in% 'Huaceae'~ 'Huales',
                                         family %in% 'Columelliaceae'~ 'Columelliales',
                                         TRUE ~ order2026))
apgV$ID <- 1:nrow(apgV)


apgIV <- read.csv('apg.csv')
apg <-apgIV |> left_join(apgV)
apgmissing <- subset(apgV, !family %in% apg$family)
apgmissing$order <- apgmissing$order2026
apgpre <- apgIV |> mutate(APG_IV_sort=40000) |> subset(order %in% apgmissing$order2026, select = -c(family)) |> unique()
apgmissing <- apgpre |> left_join(apgmissing)
apg<-apg|>rbind(apgmissing)

familylink2 <- read.csv('familylink2.csv')
genus.family.order <- pow.gen |> left_join(apg)
q <- subset(familylink2, !genus %in% genus.family.order$taxon)
q1 <- q |> left_join(apg)


######ReBuild----
colnames(apgIV)
missingords <- apgV |> subset(!order2026 %in% apgIV$order)
updatedorder <- apgIV |> mutate(
  order = case_when(family %in% c('Cardiopteridaceae','Stemonuraceae') ~ 'Cardiopteridales',
                    family %in% c('Huaceae') ~ 'Huales',
                    family %in% c('Columelliaceae') ~ 'Columelliales',
                    family %in% c('Oncothecaceae') ~ 'Oncothecales',
                    TRUE ~ order))
missingfams <- apgV |> subset(!family %in% apgIV$family)
apgpre <- apgIV |> mutate(APG_IV_sort=40000) |> subset(order %in% missingfams$order2026, select = -c(family)) |> unique()
apgpre <- apgpre |> left_join(missingfams[,c("order2026","family")], by=join_by(order==order2026))
updatedorder <- updatedorder |> rbind(apgpre)
apg <- updatedorder |> left_join(apgV)
apg <- apg |> mutate(apgVsort = case_when(APG_IV_sort < 40000 ~ APG_IV_sort,
                                          TRUE ~ 40000+ID ))

anymissingfam <- pow.gen |> subset(!family %in% apg$family)#reveals families not of concern.

excessfams <- apg |> subset(APG_IV_sort >=40000 & is.na(apgVsort))
write.csv(excessfams, 'excessfams.csv')
sfams <-
c('Ixioliriaceae	Tecophilaeaceae
Apodanthaceae	Rafflesiaceae
Peraceae	Euphorbiaceae
Bataceae	Salvadoraceae
Tamaricaceae	Frankeniaceae
Sarcobataceae	Phytolaccaceae
Sladeniaceae	Pentaphylacaceae
Codonaceae	Boraginaceae
Wellstediaceae	Boraginaceae
Hydrophyllaceae	Boraginaceae
Namaceae	Boraginaceae
Heliotropiaceae	Boraginaceae
Cordiaceae	Boraginaceae
Ehretiaceae	Boraginaceae
Calceolariaceae	Gesneriaceae
Mazaceae	Orobanchaceae
Phrymaceae	Orobanchaceae
Wightiaceae	Orobanchaceae
Paulowniaceae	Orobanchaceae
Phyllonomaceae	Helwingiaceae')
sfams <- sfams |> strsplit('\\s')
sfams <- unlist(sfams)
ns <- 1:length(sfams)
ns.even<- ns[floor(ns/2)==ns/2]
ns.odd <- ns[!ns %in% ns.even]
sfams <- data.frame(apgIV=sfams[ns.odd],apgV=sfams[ns.even])
pow.gen <- pow.gen |> left_join(sfams, by=join_by(family==apgIV))
pow.gen <- pow.gen |> mutate(family = ifelse(!is.na(apgV), apgV, family))
apgfams <- subset(apg, apgVsort > 40000)$family
new.gen <- subset(pow.gen, family %in% apgfams)
nonapg <- subset(apg, APG_IV_sort < 40000)$family
old.gen <- subset(familylink2, family %in% nonapg)
new.gen$genus <- new.gen$taxon
new.gen <- new.gen[,colnames(old.gen)] |> rbind(old.gen)
apgV1 <- apg |> mutate(APG_V_sort = case_when(APG_IV_sort < 40000 ~ APG_IV_sort,
                                            TRUE ~ apgVsort))

apgV1 <- apgV1[,c("APG_V_sort", colnames(apgIV))]
apgV1$APG_IV_sort <- NULL
apgV1 <- apgV1 |> subset(!is.na(APG_V_sort))
write.csv(apgV1, 'apgV.csv', row.names = F, na="")
write.csv(new.gen, 'familylink3.csv', row.names = F, na="")
