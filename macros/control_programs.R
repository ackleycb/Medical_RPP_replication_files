#=============================================================================
# MACRO PROGRAM: control_programs.R
#
# Plotting themes, color palettes, and generic plotting helpers used by the
# combined analysis programs 
#-----------------------------------------------------------------------------
# Color palettes
#-----------------------------------------------------------------------------
pub_pal_colors <- c("#386cb0","#fdb462","#7fc97f","#ef3b2c","#662506","#a6cee3","#fb9a99","#984ea3","#ffff33")

col1 <- '#FF5C35'
col2 <- '#FCEAD7'
col3 <- '#48639C'
col4 <- '#3EA380'
col5 <- '#ECB871'
plot_font <- 'sans'
axis_line_col <- '#192733'

# Sequential blue/green palettes used for the n-tile choropleth maps.
blue4_pal <- c('#eff3ff','#bdd7e7','#6baed6','#2171b5')

blue5_pal <- c('#eff3ff','#bdd7e7','#6baed6','#3182bd','#08519c')

ybg4_pal <- c('#f0f9e8','#bae4bc','#7bccc4','#2b8cbe')

ybg5_pal <- c('#f0f9e8','#bae4bc','#7bccc4','#43a2ca','#0868ac')



#-----------------------------------------------------------------------------
# theme_Publication: shared ggplot theme for the paper's figures.
#-----------------------------------------------------------------------------
theme_Publication <- function(base_size=12, base_family="Times") {
  library(grid)
  library(ggthemes)
  (theme_foundation(base_size=base_size)
    + theme(plot.title = element_text(face = "bold",
                                      size = rel(1.1)),
            text = element_text(),
            panel.background = element_rect(colour = NA),
            plot.background = element_rect(colour = NA),
            panel.border = element_rect(colour = NA),
            axis.title = element_text(size = rel(1)),
            axis.title.y = element_text(angle=90,vjust =2),
            axis.title.x = element_text(vjust = -0.2),
            axis.text = element_text(),
            axis.line = element_line(colour="black"),
            axis.ticks = element_line(),
            panel.grid.major = element_line(colour="#f0f0f0"),
            panel.grid.minor = element_blank(),
            legend.key = element_rect(colour = NA),
            legend.position = "bottom",
            legend.direction = "horizontal",
            legend.key.size= unit(0.2, "cm"),
            legend.margin = unit(0, "cm"),
            plot.margin=unit(c(10,5,5,5),"mm"),
            strip.background=element_rect(colour="#f0f0f0",fill="#f0f0f0"),
            strip.text = element_text(face="bold")
    ))

}

#-----------------------------------------------------------------------------
# theme_map: minimal theme (no axes/grid) for the choropleth maps.
#-----------------------------------------------------------------------------
theme_map <- function(){
    theme(legend.position = 'bottom',
          legend.direction = 'horizontal',
          legend.title = element_text(hjust=0.5, size=8),
          legend.text = element_text(size=11),
          plot.title = element_text(hjust = 0.5, size=17),
          axis.line=element_blank(),
          axis.text=element_blank(),
          axis.ticks=element_blank(),
          axis.title=element_blank(),
          panel.background=element_blank(),
          panel.border=element_blank(),
          panel.grid=element_blank())


}

#-----------------------------------------------------------------------------
# barfun: generic percentage bar-chart builder (horizontal or flipped).
#-----------------------------------------------------------------------------
barfun <- function(dta,ptitle='',xvar,yvar,hor=FALSE,
                   y_top=1,lsize = 10, tsize = 12,
                   bar_color=col1,y_sep=.1,bar_width=.5,
                   ylab='% of total respondents',xlab='',low_cutoff = NULL,
                   add_bar_value=FALSE){

  plt <- ggplot(dta, aes(x=.data[[xvar]], y=.data[[yvar]])) +
    geom_bar(stat = "identity",fill=bar_color,width = bar_width) +
    scale_x_discrete(limits = dta %>% select(any_of(xvar)) %>% pull()) +
    scale_y_continuous(breaks = seq(0,y_top,y_sep),
                       labels = scales::percent_format(accuracy = 5L),
                       limits = c(0,y_top)) +
    labs(y = ylab, x = xlab,
         title = ptitle) +
    theme(
      axis.title.x = element_text(size = 12,family = plot_font))
  if(hor==FALSE){
    plt <- plt + coord_flip()}
  if(add_bar_value==TRUE){
    plt <- plt +
      geom_text(aes(label=share_perc,family='sans'),
                position = position_dodge(width=.4),hjust=-.3)
  }
  return(plt)
}

