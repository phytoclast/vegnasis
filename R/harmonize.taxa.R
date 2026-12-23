#upgrade taxonomy ----
#This function synonymizes taxa with BONAP or Kew's Plants of the World Online circa 2022.
#' Harmonize taxa
#' @description
#' This function synonymizes taxa with BONAP (Biota of North America Program), Kew's Plants of the World Online (POW) circa 2026 (https://powo.science.kew.org/), World Plants 2023 (https://www.worldplants.de/), or USDA's PLANTS 2023 database.  This ensures that aggregating functions work off a shared taxonomic backbone. An option exists to replace commonly misapplied Old World binomials: Equisetum hyemale, Athyrium filix-femina, Cypripedium calceolus, and Osmunda regalis, with: Equisetum praealtum, Athyrium angustum, Cypripedium parviflorum, and Osmunda spectabilis, respectively. New as of 2026: Algae, lichens, and bryophytes are synonymized with GBIF circa 2026, unless USDA is specified (lichens and bryophytes only).
#'
#' @param taxa Plant name as recorded in original plot data
#' @param sensu Which taxonomy to follow for accepted names (options: BONAP = 'bonap'; Kew's POW = 'kew'; World Plants = 'wplants'; USDA PLANTS = 'usda')
#' @param ignore.na Ignore missing synonyms and retain original names. If false, missing values will propagate, revealing that the chosen taxonomy within this geography doesn't address this name.
#' @param fix Optional fix for commonly misapplied Old World binomials to ensure they are assigned to North American species before synonymizing.
#'
#' @return Accepted name
#' @export
#'
#' @examples
#' veg <- vegnasis::nasis.veg |> clean.veg()
#' veg$taxon <- harmonize.taxa(veg$taxon)
#' taxa = c('Trientalis borealis', 'Athyrium filix-femina')
#' taxa = harmonize.taxa(taxa, fix = TRUE, sensu = 'bonap'); taxa
#' taxa = harmonize.taxa(taxa, fix = TRUE, sensu = 'usda'); taxa
harmonize.taxa <- function(taxa, sensu = 'bonap', ignore.na =TRUE, fix=FALSE){
  x  <-  data.frame(taxa=taxa)
  if(fix){
    fixtaxa <- data.frame(america=c('Sambucus canadensis', 'Cornus sericea', 'Equisetum praealtum', 'Athyrium angustum', 'Cypripedium parviflorum' , 'Osmunda spectabilis'), auctnon=c('Sambucus nigra','Cornus alba','Equisetum hyemale', 'Athyrium filix-femina', 'Cypripedium calceolus', 'Osmunda regalis'))
    x <- x |> left_join(fixtaxa, by=c('taxa'='auctnon'), multiple = 'first')
    x <- x |> mutate(taxa = ifelse(is.na(america), taxa, america))
  }
  x <- x |> left_join(syns3, by = join_by(taxa==taxon), multiple = 'first')


  if(sensu %in% 'wplants'){
    x <- x |> mutate(return = case_when(!is.na(wplants) ~ wplants,
                                        !is.na(gbif) ~ gbif,
                                        ignore.na ~ taxa))

  }else if(sensu %in% 'kew'){
    x <- x |> mutate(return = case_when(!is.na(kew) ~ kew,
                                        !is.na(gbif) ~ gbif,
                                        ignore.na ~ taxa))
  }else if(sensu %in% 'usda'){
    x <- x |> mutate(return = case_when(!is.na(usda) ~ usda,
                                        !is.na(gbif) ~ gbif,
                                        ignore.na ~ taxa))
  }else{
    x <- x |> mutate(return = case_when(!is.na(bonap) ~ bonap,
                                        !is.na(gbif) ~ gbif,
                                        ignore.na ~ taxa))}
  return(x$return)}

#fill USDA PLANTS Symbols ----
#This function fills in missing USDA PLANTS symbols if they exist.
fill.usda.symbols <- function(taxa, symbol=NA){
  x  <-  data.frame(taxa=taxa, symbol=symbol)
  x <- x |> left_join(usdaplants[,c('taxon','sym')], by=c('taxa'='taxon'), multiple = 'first')
  x <- x |> mutate(symbol = ifelse(is.na(symbol), sym, symbol))
  return(x$symbol)}

#This function fills in missing plant names from USDA symbols if they exist.
fill.taxon.from.symbols <- function(symbol, taxa=NA){
  x  <-  data.frame(symbol=symbol, taxa=taxa)
  x <- x |> left_join(usdaplants[,c('taxon','sym')], by=c('symbol'='sym'), multiple = 'first')
  x <- x |> mutate(taxon = ifelse(is.na(taxa), taxon, taxa))
  return(x$taxon)}
