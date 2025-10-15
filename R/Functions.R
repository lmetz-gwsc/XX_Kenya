### FUNCTIONS TO BE USED IN TEMPLATES
library(ggplot2)
library(rlang)

projection_graph <- function(y_val, y_min, y_max, y_lab, y_lab_type, 
                             lim_min, lim_max, color_pal) {
  # Convert facet column names strings to symbols if not NA
  facet1 <- sym(category_name)
  facet2 <- if (!is.na(category_name2)) sym(category_name2) else NULL
  graph <- ggplot() + 
      geom_point(data = comb_proj[which(comb_proj$ssp==0),], 
                 aes(x = future, y = {{ y_val }}, color = future_ssp),  
                 position = position_dodge(0.9), stat = 'identity', size = 5) +
      geom_crossbar(dat = comb_proj, 
                    aes(x = future, y = {{ y_val }}, ymin = {{ y_min }},
                        ymax = {{ y_max }}, color = future_ssp, fill = future_ssp, group = future_ssp),
                    width = 0.5, alpha = 0.5,
                    position = position_dodge(0.8)) +
      geom_text(data = comb_proj[which(comb_proj$ssp!=0),], 
                aes(x = future, y = {{ y_max }}, label = future, color = future_ssp), 
                position = position_dodge(0.9), vjust = -1.5, family = "mono") +
      geom_text(data = comb_proj[which(comb_proj$ssp!=0),], 
                aes(x = future, y = {{ y_max }}, label = paste0("SSP",ssp), color = future_ssp), 
                position = position_dodge(0.9), vjust = -0.2, family = "serif") +
      geom_text(data = comb_proj[which(comb_proj$ssp==0),], 
                aes(x = future, y = {{ y_val }}, label = future, color = future_ssp), 
                position = position_dodge(0.9), vjust = -1, family = "mono") +
      scale_color_manual(values = color_pal) + 
      scale_fill_manual(values = color_pal) +  
      labs(x = 'Time Period', y = y_lab, color = 'Time Period') + 
      scale_y_continuous(labels = ~ paste0(.x, y_lab_type), limits = c(lim_min, lim_max * 1.1)) +
      theme_classic() + 
      theme(text = element_text(family = "sans"),
            panel.grid.major.y = element_line(color = alpha("#8e908f", 0.7), linetype = '15', size = 1),
            axis.title = element_text(family = "mono", color = "#000000", face = 'bold'),
            axis.text = element_text(color = "#636363"),
            legend.position = "none",
            axis.line.y = element_blank(),
            axis.line.x = element_line(color = "#636363"),
            strip.background = element_blank(),
            axis.ticks = element_blank()) +
      theme(panel.background = element_rect(fill = 'transparent'),
            plot.background = element_rect(fill = 'transparent', color = NA),
            legend.background = element_rect(fill = 'transparent'))
  if (is.null(facet2)) {
    graph <- graph +
      facet_wrap(vars(!!facet1), ncol = cat.no/2)
  } else {
    graph <- graph + 
      facet_grid(rows = vars(!!facet1),
                 cols = vars(!!facet2)) 

  }
}

difference_graph <- function(yint, y_val, y_min, y_max, y_lab, y_lab_type, 
                             lim_min, lim_max, color_pal) {
  # Convert facet column names strings to symbols if not NA
  facet1 <- sym(category_name)
  facet2 <- if (!is.na(category_name2)) sym(category_name2) else NULL
  graph <- ggplot() + 
    geom_hline(yintercept = yint, color = "#636363") +
    geom_crossbar(dat = comb_diff, 
                  aes(x = future, y = {{ y_val }}, ymin = {{ y_min }},
                      ymax = {{ y_max }}, color = future_ssp, fill = future_ssp, group = future_ssp),
                  width = 0.5, alpha = 0.5,
                  position = position_dodge(0.8)) +
    geom_text(dat = comb_diff, 
              aes(x = future, y = {{ y_max }}, label = future, color = future_ssp), 
              position = position_dodge(0.9), vjust = -1.5, family = "mono") +
    geom_text(dat = comb_diff, 
              aes(x = future, y = {{ y_max }}, label = paste0("SSP", ssp), color = future_ssp), 
              position = position_dodge(0.9), vjust = -0.2, family = "serif") +
    scale_color_manual(values = color_pal[3:6]) + 
    scale_fill_manual(values = color_pal[3:6]) +  
    labs(x = 'Time Period', y = y_lab, color = 'Time Period') + 
    scale_y_continuous(labels = ~ paste0(.x, y_lab_type), limits = c(lim_min, lim_max * 1.1)) +
    theme_classic() + 
    theme(text = element_text(family = "sans"),
          panel.grid.major.y = element_line(color = alpha("#8e908f", 0.7), linetype = '15', size = 1),
          axis.title = element_text(family = "mono", color = "#000000", face = 'bold'),
          axis.text = element_text(color = "#636363"),
          legend.position = "none",
          axis.line.y = element_blank(),
          axis.line.x = element_line(color = "#636363"),
          strip.background = element_blank(),
          axis.ticks = element_blank()) +
    theme(panel.background = element_rect(fill = 'transparent'),
          plot.background = element_rect(fill = 'transparent', color = NA),
          legend.background = element_rect(fill = 'transparent'))
  
  if (is.null(facet2)) {
    graph <- graph +
      facet_wrap(vars(!!facet1), ncol = cat.no/2)
  } else {
    graph <- graph + 
      facet_grid(rows = vars(!!facet1),
                 cols = vars(!!facet2)) 
  }
  
  return(graph)
}

distribution_graph <- function(xint, dataframe, metric, xlab, x_lab_type ) {
  #xint is the x intercept, typically 1 for ratios or 0 for raw difference
  #dataframe is the dataframe where your data resides eg. cmip_normals
  #metric is the column of the dataframe you want to call eg. cmip_precip_ratio
  #xlab is how you want to label your x label eg. Precipitation (mm)
  #x_lab_type is any symbol you want added to the numerical x label, often a degree symbol
  
  # Convert facet column names strings to symbols if not NA
  facet1 <- sym(category_name)
  facet2 <- if (!is.na(category_name2)) sym(category_name2) else NULL
  
  #aggregate to be able to display by model
  count <- dataframe %>%
    mutate(bin = round({{ metric }}, 2)) %>%
    group_by(ssp, future, model, !!facet1, !!facet2) %>%
    count(bin)
  
  count_summary <- count %>%
    group_by(ssp, future, model, !!facet1, !!facet2) %>%
    summarize(min = min(bin),max = max(bin))
  
  probs <- dataframe %>%
    group_by(ssp, future, !!facet1, !!facet2) %>%
    summarize(
      q90 = quantile({{ metric }}, 0.90, na.rm = TRUE),
      q80 = quantile({{ metric }}, 0.80, na.rm = TRUE),
      q70 = quantile({{ metric }}, 0.70, na.rm = TRUE),
      q60 = quantile({{ metric }}, 0.60, na.rm = TRUE),
      q50 = quantile({{ metric }}, 0.50, na.rm = TRUE),
      q40 = quantile({{ metric }}, 0.40, na.rm = TRUE),
      q30 = quantile({{ metric }}, 0.30, na.rm = TRUE),
      q20 = quantile({{ metric }}, 0.20, na.rm = TRUE),
      q10 = quantile({{ metric }}, 0.10, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    pivot_longer(
      cols = starts_with("q"),
      names_to = "quantile",
      values_to = "value"
    ) %>%
    mutate(
      quantile = as.numeric(sub("q", "0.", quantile))  # convert q90 → 0.90, etc.
    )
  
  graph <- ggplot() +
    geom_bar(data = count, aes(x = bin, y =n, fill = model),stat = "identity")+
    geom_vline(data = probs, aes(xintercept = value),
               color = "#8e908f", linetype = "dashed") +
    geom_vline(xintercept = xint, color = "#636363") +
    labs(x = xlab, y = "Occurrence") +
    scale_x_continuous(labels = ~ paste0(.x, x_lab_type))+
    theme(text = element_text(family = "sans"),
          panel.grid.major.y = element_line(color = alpha("#8e908f", 0.7), linetype = '15', size = 1),
          axis.title = element_text(family = "mono", color = "#000000", face = 'bold'),
          axis.text = element_text(color = "#636363"),
          legend.position = "none",
          axis.line.y = element_blank(),
          axis.line.x = element_line(color = "#636363"),
          strip.background = element_blank(),
          axis.ticks = element_blank()) +
    theme(panel.background = element_rect(fill = 'transparent'),
          plot.background = element_rect(fill = 'transparent', color = NA),
          legend.background = element_rect(fill = 'transparent'))
  
  if (is.null(facet2)) {
    graph <- graph + 
      facet_grid(cols = vars(!!facet1), rows = vars(ssp, future), scales = 'free_y')
  } else {
    graph <- graph + 
      facet_grid(cols = vars(!!facet1, !!facet2), rows = vars(ssp, future), scales = 'free_y')
  }
  
  output_list <- list(graph = graph,
                      table = count_summary,
                      table_qs = probs)
  
  return(output_list)
}


model_agreement_direction <- function(dataframe, metric, thresh, title) {
  #dataframe is the dataframe where your data resides eg. cmip_normals
  #metric is the column of the dataframe you want to call eg. cmip_precip_ratio
  #thresh is the value at which no change is occuring, often 1 for precip and 0 for temp
  #title is the metric you are plotting which will be printed at the top of the figure
  
  # Convert facet column names strings to symbols if not NA
  facet1 <- sym(category_name)
  facet2 <- if (!is.na(category_name2)) sym(category_name2) else NULL
  
  mod_agr_direction <- dataframe %>%
    mutate(increase = ifelse({{ metric }} > thresh, 1, 0)) %>%
    group_by(x, y, ssp, future, !!facet1, !!!facet2) %>%
    summarize(model_pos = sum(increase)) %>%
    mutate(bins = ifelse(model_pos %in% c(0,1), "All Agree - Decrease",
                         ifelse(model_pos %in% c(2:4), "Most Agree - Decrease",
                                ifelse(model_pos %in% c(5:7), "Slightly more indicate decrease",
                                       ifelse(model_pos %in% c(8,9), "50-50",
                                              ifelse(model_pos %in% c(10:12), "Slightly more indicate increase",
                                                     ifelse(model_pos %in% c(13:15), "Most Agree - Increase", "All Agree - Increase"))))))) %>%
    mutate(bins = factor(bins, levels = c("All Agree - Increase", "Most Agree - Increase", "Slightly more indicate increase", "50-50",
                                          "Slightly more indicate decrease","Most Agree - Decrease","All Agree - Decrease")))
  
  graph <- ggplot(mod_agr_direction)+
    geom_raster(aes(x = x , y = y, fill = bins), show.legend = TRUE) +
    scale_fill_manual(values = c("All Agree - Decrease" = "#BB0103","Most Agree - Decrease" = "#ff5e3f","Slightly more indicate decrease" = "#ffa47d",
                                 "50-50" = "#FFFFFF","Slightly more indicate increase" = "#E7F9FF","Most Agree - Increase" = "#8F88D2","All Agree - Increase" = "#1207A3"), 
                      limits = c( "All Agree - Decrease", "Most Agree - Decrease", "Slightly more indicate decrease", 
                                  "50-50", "Slightly more indicate increase", "Most Agree - Increase", "All Agree - Increase"), 
                      drop=FALSE) + 
    geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'black') +
    labs(fill = 'Model \nAgreement', title = title)+
    facet_grid(future ~ ssp) + 
    theme_classic()+
    theme(panel.grid = element_blank(),
          axis.title.x = element_blank(),
          axis.title.y = element_blank())
  
  return(graph)
}

model_agreement_magnitude <- function(dataframe, metric, color, title) {
  #dataframe is the dataframe where your data resides eg. cmip_normals
  #metric is the column of the dataframe you want to call eg. cmip_precip_ratio
  #color is the upper end of the color ramp you want to use, eg. "darkblue" or "darkred"
  #title is the metric you are plotting which will be printed at the top of the figure
  
  # Convert facet column names strings to symbols if not NA
  facet1 <- sym(category_name)
  facet2 <- if (!is.na(category_name2)) sym(category_name2) else NULL
  
  mod_agr_mag <- dataframe %>%
    group_by(x,y,ssp, future,!!facet1, !!!facet2) %>%
    summarize(range = max({{ metric }})- abs(min({{ metric }})))
  
  graph <- ggplot(mod_agr_mag)+
    geom_raster(aes(x = x , y = y, fill = range)) +
    scale_fill_gradient(low = "white", high = color)+ 
    geom_spatvector(data = shapefile_proj, fill = 'transparent', color = 'black') +
    labs(fill = 'Range of Model \nPrediction', title = title)+
    facet_grid(future ~ ssp) + 
    theme_classic()+
    theme(panel.grid = element_blank(),
          axis.title.x = element_blank(),
          axis.title.y = element_blank())
  
  return(graph)
}




