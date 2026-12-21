#=============================================================================
# MACRO PROGRAM: map_funs.R
#
# State choropleth ("n-tile") map builders used to produce the price-level
# maps (e.g. Figure 1). Sourced by combined_analysis_pt1.R; not run directly.
#
# Depends on objects/functions from the other macro programs and packages:
#   %notin%      (ackley_funs.R)
#   theme_map(), blue5_pal   (control_programs.R)
#   usmap / usmapdata / ggrepel / sf
#
# Provides:
#   add_state_labs()  - overlay state abbreviations (and optional values) on a
#                       usmap plot, with special handling for the small,
#                       crowded Northeast states.
#   make_ntile_map()  - bin a state-level variable into n quantiles and draw
#                       the shaded map with a legend of value ranges.
#=============================================================================




# Centroid label positions for the "main" (non-crowded) states. Small manual
# adjustments to label size (lsize) and vertical justification (vj) improve
# legibility for a handful of states.
centroid_labels_main <- usmapdata::centroid_labels('state') %>%
  mutate(state=abbr,
  )%>% filter(state%notin% c('RI','DC','DE','NH','MA','MD','NJ','CT')) %>%
  mutate(lsize = 3,
         lsize = ifelse(state %in%c("VT"),2.75,lsize),
         lsize = ifelse(state %in%c("WV","TN",'KY'),2.75,lsize),
         lsize = factor(lsize),
         vj = ifelse(state=='VT',-1,.45),
         vj = ifelse(state == "HI",2,vj),
  )


# Centroid label positions for the small, crowded Northeast states, which are
# labeled off to the side (horizontal justification hj) rather than in place.
centroid_labels_NE <- usmapdata::centroid_labels('state') %>%
  mutate(state=abbr,
  ) %>% filter(state%in% c('RI','DE','MA','NH','NJ','CT','MD')) %>%
         mutate(
           hj = ifelse(state %in%c('MD','DE'),1,2.5))



#-----------------------------------------------------------------------------
# add_state_labs(): overlay state labels (abbreviation + optional formatted
# value) onto an existing usmap plot `base_plot`, using ggrepel to avoid
# overlap. `lab_dat` supplies the value column named by `lab_var`.
#-----------------------------------------------------------------------------
 add_state_labs <- function(base_plot,lab_dat,lab_var,add_values=TRUE,
                            dgts = 2){


   centroid_labels1 <- centroid_labels_main %>%
      left_join(.,lab_dat, by = 'state')  %>%
     mutate(
   !!sym(lab_var) := ifelse(is.na(!!sym(lab_var)),"",sprintf(!!sym(lab_var),fmt = paste0("%0.",dgts,"f"))),
        state_lab = paste(abbr,!!sym(lab_var),sep = "\n"))

   centroid_labels2 <- centroid_labels_NE %>%
      left_join(.,lab_dat, by = 'state')  %>%
     mutate(
   !!sym(lab_var) := ifelse(is.na(!!sym(lab_var)),"",sprintf(!!sym(lab_var),fmt = paste0("%0.",dgts,"f"))),
        state_lab = paste(abbr,!!sym(lab_var)))

   # add_values = FALSE -> show only the state abbreviation (no numeric label).
   if(add_values==FALSE){
      centroid_labels1 <- centroid_labels1 %>% mutate(state_lab =paste(abbr,""))
      centroid_labels2 <- centroid_labels2 %>% mutate(state_lab = paste(abbr,""))
   }


   p_out <- base_plot + ggrepel::geom_text_repel(data = centroid_labels1,
                                    aes(
                                      label = state_lab,
                                      geometry = geom,
                                      size = lsize,
                                      vjust = vj),
                                    stat = "sf_coordinates",
                                    min.segment.length = .15,
                                    box.padding = .1,
                                    point.size=NA)  +
     ggrepel::geom_text_repel(data = centroid_labels2 ,
                              size=2.5,
                              aes(
                                label = state_lab,
                                geometry = geom,
                                hjust = hj,
                                vjust=2),
                              stat = "sf_coordinates",
                              min.segment.length = 0,
                              xlim = 2360000,
                              box.padding = .4,
                              force = 10,
                              point.size=NA) +
           scale_size_manual(limits = factor(c(2.75,3)),values = c(2.75,3),guide='none') +
          theme_map() +
           theme(
             legend.position = 'right',
             legend.justification = 'bottom',
             legend.direction = 'vertical',
             legend.box.spacing = unit(-60,'pt'),
             plot.margin = margin(1,1,1,1,'cm'),
             legend.text = element_text(size=7.5),
             legend.title = element_text(size=7.5)) +
           guides(fill = guide_legend(reverse = TRUE))

   return(p_out)
   print(p_out)
 }



#-----------------------------------------------------------------------------
# make_ntile_map(): bin `var` into `ntiles` quantiles and draw the shaded state
# map. Missing states are drawn in light grey with a "Missing Data" legend
# entry. The legend labels report the value range within each quantile bin.
#-----------------------------------------------------------------------------
 make_ntile_map <- function(dta,
                            var,
                            varlab='',
                            ntiles=5,
                            color_sceheme = blue5_pal,
                            add_values=TRUE,
                            miss_lab= "Missing Data"){

   # If any states are missing, prepend a grey level for them.
   na_test <- sum(is.na(dta %>% select(!!sym(var)) %>% pull()))

   if(na_test == 0){flevs <- paste0(c(1:ntiles))}
   if(na_test > 0){
      flevs <-paste0(c("Missing",1:ntiles))
   color_sceheme <- c('lightgrey',color_sceheme)}


   # Assign each state to a quantile bin and record the bin's value range.
   d_map <- dta %>%
     mutate(
        qtile = ntile(!!sym(var),ntiles),
        qtile = ifelse(is.na(qtile),"Missing",paste(qtile))) %>%
     group_by(qtile) %>%
     mutate(
       qtile_ll = round(min(!!sym(var)),digits = 2),
       qtile_ul = round(max(!!sym(var)),digits = 2),
       qtile= factor(qtile,levels = flevs)
                   ) %>% ungroup()

   #return(d_map$qtile)

   # Build the legend labels ("<low>-<high>" per bin, or the missing label).
   qt_labs <- d_map %>%
     distinct(qtile,qtile_ll,qtile_ul) %>%
     mutate(
       qlab = ifelse(qtile!="Missing",
                     paste0(qtile_ll,'-',qtile_ul),
                    miss_lab)
     ) %>% arrange(qtile)
   #return(qt_labs$qtile)

   p <- plot_usmap(data = d_map ,
                   values = "qtile", color = "black",labels = FALSE) +
     scale_fill_manual(values = color_sceheme,
                       limits = qt_labs$qtile,
                       labels = qt_labs$qlab,
                       name=varlab)

   p <- add_state_labs(p,d_map,var,add_values=add_values)
   return(p)

 }
