plotASVs <- function( asvs, taxRank="Genus", graphYmax=1.0, tit="", psObj=ps007_cleaned_sqrt_prop){
                  PS_asvs <- prune_taxa(asvs, psObj)
                  ps.justPalsa <- subset_samples(PS_asvs, Subsite=="Palsa")
                  ps.justThermokarst <- subset_samples(PS_asvs, Subsite=="Thermokarst")
                  asvsPlot.Pal <- plot_bar(ps.justPalsa, x="DepthSection", fill = taxRank, facet_grid=~Core ) +
                     geom_bar(aes(color=get(taxRank), fill=get(taxRank)), stat="identity", position="stack") +
                     theme(axis.text=element_text(size=12)) +
                     theme(
                     #       axis.text.y=element_blank(),
                     #       axis.ticks.y=element_blank(),
                            legend.position="none",
                            ) +
                     labs(title='Palsa') + theme(plot.title = element_text(hjust = 0.5))
                  asvsPlot.tk  <- plot_bar(ps.justThermokarst, x="DepthSection", fill = taxRank, facet_grid=~Core ) +
                     geom_bar(aes(color=get(taxRank), fill=get(taxRank)), stat="identity", position="stack") +
                     theme(axis.text=element_text(size=12)) +
                     theme(
                            axis.text.y=element_blank(),
                            axis.ticks.y=element_blank(),
                            legend.text=element_text(size=20)
                           ) +
                           guides(color="none") +
                     ylab(NULL) +
                     labs(title='Thermokarst') + theme(plot.title = element_text(hjust = 0.5))
                  asvsPlot <- asvsPlot.Pal + asvsPlot.tk +
                                   plot_annotation(title=tit,
                                          theme = theme(plot.title = element_text(size = 18, hjust=0.5)))
                  asvsPlot & ylim(min(0), max(graphYmax))
                  }


