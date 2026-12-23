#link taxonomy ----
#This function parses genus from taxa and links to family according to APG IV taxonomy (vascular plants only). If binomial is phylogenetically inconsistent with the type species of the genus, the family will be incorrect. Harmonizing taxa first is recommended. Taxonomy for flowering plants is based on APG V (2026). Conifers is based on Yang et al (2022). Ferns and fern allies follows PPG I (2016). Bryophytes, algae, and lichen taxonomy is based on the GBIF taxonomy backbone (2026).
# taxa=veg$taxon

#' Link Taxonomy
#'
#' This function parses genus from taxa and links to family according to latest taxonomy. If binomial is phylogenetically inconsistent with the type species of the genus, the family will be incorrect. Harmonizing taxa first is recommended. Taxonomy for flowering plants is based on APG V (2026). Conifers is based on Yang et al (2022). Ferns and fern allies follows PPG I (2016). Bryophytes, algae, and lichen taxonomy is based on the GBIF taxonomy backbone (2026).
#'
#'
#' @param taxa Species or genus
#' @param taxrank Numeric index of desired rank: 1=genus; 2=family; 3=order; 4=superorder; 5=subclass; 6=class; 7=superclass; 8=subphylum; 9=phylum(division).
#'
#' @returns Higher ranked taxon if one has been recorded.
#' @export
#' @references
#' Angiosperm Phylogeny Group, Byng, J.W., Chase, M.W., Christenhusz, M.J., Fay, M.F., Li, D.Z., Ma, H., Mabberley, D.J., Soltis, D.E., Soltis, P.S. and Stevens, A.P.F., 2026. Large‐scale nuclear and plastid phylogenomic analyses inform an updated Angiosperm Phylogeny Group classification: APG V. Journal of Systematics and Evolution, 64(5), pp.845-874.
#'
#' GBIF Secretariat (2023). GBIF Backbone Taxonomy. Checklist dataset https://doi.org/10.15468/39omei accessed via GBIF.org on 2026-07-13.
#'
#' PPG I, 2016. A community‐derived classification for extant lycophytes and ferns. Journal of systematics and evolution, 54(6), pp.563-603.
#'
#' Yang, Y., Ferguson, D.K., Liu, B., Mao, K.S., Gao, L.M., Zhang, S.Z., Wan, T., Rushforth, K. and Zhang, Z.X., 2022. Recent advances on phylogenomics of gymnosperms and a new classification. Plant diversity, 44(4), pp.340-350.
#'
#' @examples
#' veg <- vegnasis::nasis.veg |> clean.veg()
#' veg$taxon <- harmonize.taxa(veg$taxon)
#' veg$genus <- link.taxonomy(veg$taxon, taxrank = 1)
#' veg$family <- link.taxonomy(veg$taxon, taxrank = 2)
link.taxonomy <- function(taxa, taxrank=2){
  x  <-  data.frame(taxa=taxa) |> mutate(genus = str_split_fixed(taxa , '[[:blank:]]',3)[,1])
  x  <-  x |> left_join(familylink)
  x  <-  x |> left_join(apg)

  rankname <- case_when(taxrank == 9 ~ 'phylum',
                        taxrank == 8 ~ 'subphylum',
                        taxrank == 7 ~ 'superclass',
                        taxrank == 6 ~ 'class',
                        taxrank == 5 ~ 'subclass',
                        taxrank == 4 ~ 'superorder',
                        taxrank == 3 ~ 'order',
                        taxrank == 2 ~ 'family',
                        taxrank == 1 ~ 'genus',
                        TRUE ~ 'taxa')
     return(x[,rankname])
  }
