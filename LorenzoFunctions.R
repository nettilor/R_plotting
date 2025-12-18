###############################################################################
# PART 1: UTILITY FUNCTIONS


#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#

#' Create labels from multiple metadata columns
#'
#' @param data A data frame containing the metadata columns to be used
#' for creating labels
#' @param columns A character vector of column names in "data" used
#' a source for the labels
#' @return A column vector of assembled labels
#' @examples data$labels <- create_label(data, c("column1", "column2", "column3"))
create_label <- function(input, columns, na_symbol, delimiter) {
  input %>%
    select(all_of(columns)) %>%
    pmap_chr(function(...) {
      values <- c(...)
      non_dash_values <- values[values != na_symbol]
      if (length(non_dash_values) > 0) {
        paste(non_dash_values, collapse = delimiter)
      } else {
        values[1]  # Return the first value if all are "-"
      }
    })
}


#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#

#' Paste columns of a dataframe to produce labels on the fly and ignore NA values
#' @example Use in ggplot2 aes() function ... fill=paste_na(col1, col2)
paste_na <- function(...) {
  mapply(function(...) {
    values <- c(...)
    if (all(is.na(values))) return(NA)
    paste(na.omit(values), collapse = " + ")
  }, ..., SIMPLIFY = TRUE, USE.NAMES = FALSE)
}


################################################################################
# PART 2: PLOTTING FUNCTIONS

#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#

#' Set global ggplot theme
set_my_ggplot_theme <- function() {
theme_set(
  theme_minimal() +
    theme(
      text = element_text(family = "Arial", size = 12),
      axis.title = element_text(face = "bold"),
      plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
      legend.position = "bottom",
      panel.grid.minor = element_blank()
      # Add more theme elements as needed
    )
)

# Set default color scales
options(
  ggplot2.continuous.colour = scale_colour_viridis_c,
  ggplot2.continuous.fill = scale_fill_viridis_c,
  ggplot2.discrete.colour = scale_colour_viridis_d,
  ggplot2.discrete.fill = scale_fill_viridis_d
)

# Set other global options
theme_update(legend.title = element_text(face = "bold"))
}


#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#


#' Custom ggplot2 theme for consistent visuals
library(tidyverse)
# for roboto custom font
library(showtext)
library(sysfonts)
# add the roboto font
font_add_google("Roboto", "roboto")

# Create a custom theme function specifying every available option in theme()
lorenzo_theme <- function() {
  theme_minimal() +
    theme(
      # Text elements
      text = element_text(family = "Arial", color = "black", size = 12),
      plot.title = element_text(face = "bold", size = 20, hjust = 0, margin=margin(b=15)),
      plot.subtitle = element_text(face = "italic", size = 12, hjust = 0),
      plot.caption = element_text(size = 12, hjust = 1),
      axis.title = element_text(face = "bold", size = 12),
      axis.title.x = element_text(size = 12, margin = margin(t = 10), vjust = 0.5),
      axis.title.y = element_text(size = 12, margin = margin(r = 10), hjust = 0.5),
      axis.text = element_text(color = "black", face="bold"),
      axis.text.x = element_text(size = 10),
      axis.text.y = element_text(size = 10),
      legend.title = element_text(face = "bold", size = 12),
      legend.text = element_text(size = 10),
      strip.text = element_text(face = "bold", size = 15, hjust=0.005), # For facet text labels
      
      # Line elements
      axis.line = element_line(color = "black", linewidth = 1),
      axis.line.x = element_line(color = "black", linewidth = 0.75),
      axis.line.y = element_line(color = "black", linewidth = 0.75),
      axis.ticks = element_line(color = "black", linewidth = 0.5),
      axis.ticks.x = element_line(color = "black", linewidth = 0.5),
      axis.ticks.y = element_line(color = "black", linewidth = 0.5),
      axis.ticks.length = unit(0.2, "cm"),
      # make dashed lines for major grid lines
      panel.grid.major = element_line(color = "grey90", linewidth = 0.3),
      panel.grid.minor = element_blank(),
      # enable next two lines to reintroduce grid lines
      #panel.grid.major = element_line(color = "grey80", linewidth = 0.25),
      #panel.grid.minor = element_line(color = "grey90", linewidth = 0.25),
      #panel.grid.major.x = element_line(color = "grey80", linewidth = 0.5),
      #panel.grid.major.y = element_line(color = "grey80", linewidth = 0.5),
      panel.grid.minor.x = element_blank(), # Hide minor grid lines for x-axis
      panel.grid.minor.y = element_blank(), # Hide minor grid lines for y-axis
      
      # Rect elements
      panel.background = element_blank(), # where the points are plotted
      plot.background = element_blank(), # the whole figure
      legend.background = element_blank(),
      legend.key = element_blank(),
      strip.background = element_blank(), # no background for facet labels
      panel.border = element_blank(), # Hide panel border
      #panel.border = element_rect(color = "grey80", fill = NA, linewidth = 0.5),
      
      # Positioning and margins
      #plot.margin = margin(t=0, r=0, b=0, l=0),
      plot.title.position = "panel", # Title above plot or panel
      plot.caption.position = "panel", # Caption at the bottom of panel or plot
      legend.position = "right", # Legend position ("top", "bottom", "left", "right")
      legend.direction = "vertical", # "horizontal" or "vertical"
      legend.justification = "center", # Justification of the legend box
      legend.box = "horizontal", # Box for the legend items
      legend.box.just = "center", # Legend box justification
      legend.spacing.x = unit(0.5, "cm"), # Spacing between legend items
      legend.spacing.y = unit(0.5, "cm"), # Spacing between legend items vertically
      legend.margin = margin(5, 5, 5, 5), # Margin around the legend
      
      # Facets
      strip.placement = "inside", # Placement of facet strips (inside/outside)
      strip.switch.pad.grid = unit(0.5, "lines"), # Padding between facet strips and plot
      strip.switch.pad.wrap = unit(0.5, "lines"), # Padding between wrapped facet strips
      panel.spacing = unit(1, "lines") # Space between facet panels
    )
}


#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#-#

#' Custom color palettes for ggplot2
color_discrete_l5 <- function() {
  return(
    c("#264653", "#2a9d8f", "#e9c46a", "#f4a261", "#e76f51")
  )
}

color_discrete_l11 <- function() {
  return(
    c("#001219", "#005f73", "#0a9396", "#94d2bd", "#e9d8a6", "#ee9b00", "#ca6702", "#bb3e03", "#ae2012", "#9b2226", "#800026")
  )
}

color_discrete_non_sequential <- function(size) {
  colors <- c("#001219", "#005f73", "#0a9396", "#94d2bd", "#e9d8a6", 
              "#ee9b00", "#ca6702", "#bb3e03", "#ae2012", "#9b2226", "#800026")
  return(sample(colors, size))  # Shuffling the color order
}


# Define a custom color palette for discrete data
custom_colors_discrete <- c(
  "#4E79A7",  # muted blue
  "#F28E2B",  # soft orange
  "#E15759",  # muted red
  "#76B7B2",  # teal
  "#59A14F",  # muted green
  "#EDC948",  # muted yellow
  "#B07AA1",  # purple
  "#FF9DA7"   # pink
)

# Define a continuous palette using a gradient
custom_colors_continuous <- c("#D4E157", "#FFCA28", "#FB8C00", "#E53935")
