#' Plot the standardised and unstandardised indices
#' 
#' In this plot the unstandardised indices is the geometric mean of the data.
#' 
#' @param index A dataframe with unstan and stan idex for the model. 
#' @param year the year or time label.
#' @param fill the fill colour for the percentiles.
#' @param probs The percentiles to be computed by the \code{quantile} function.
#' @param rescale the index of the series to rescale to. If set to NULL then no rescaling is done.
#' @param show_unstandardised show the unstandardised series or not.
#' @return a \code{ggplot} object.
#' @import ggplot2
#' @import dplyr
#' @import tidyr
#' @importFrom cowplot theme_cowplot 
#' @export
#' 
plot_index <- function(index, 
                       component = 'Combined',
                       probs = c(0.25, 0.75),
                       rescale = 1,
                       show_unstandardised = TRUE,
                       overlay = FALSE,
                      custom_theme = NULL, 
                      custom_palette = default_palette) {
  
  # Default component "Combined", overwrite it if it does not exist
  if(length(unique(index$Index))==1) component <- unique(index$Index)
  
  # Filter to only one index (bin or pos) if we are not looking for combined
  if (component!= "Combined") {
    index <- index %>%
      filter(Index == component)
  }
  
  # Conditionally remove unstandardised idx
  if (!show_unstandardised|component=='Combined') {
    index <- filter(index, is_stan)
  }
  
  # no unscaled component if not binomial index
  if (component!='Binomial') {
    index <- filter(index, is_scaled)
  }
  
  # ---Some plot stying elements---
  lighten <- colorRampPalette(c(custom_palette['main'], "white"))(100)[40]
  legend.margin.b <- ifelse(component=='Binomial', -30, 10)
  
  #--- Overlayed Plot ---

  if (overlay){
    myColors <- unname(custom_palette[c( 'extra2', 'extra1', 'current')])
    p <- ggplot(index, aes(x = level, y = mean, group = Index, colour = Index, fill = Index)) +
      geom_ribbon(aes(ymin = Lower, ymax = Upper),
                  data = filter(index, is_stan),
                  color = NA, alpha = 0.1) +
      #geom_pointrange(aes(ymin = Lower, ymax = Upper)) +
      geom_line() +
      geom_point(size = 2) +
      geom_hline(yintercept=1, linetype = "22", color = lighten, linewidth = 0.25)+
      
      labs(x = "Fishing year", y = "Index") +
      scale_y_continuous(limits = function(x) c(0, max(pretty(x))), 
                         expand = c(0, 0))+
      scale_color_manual(values = myColors)+
      scale_fill_manual(values = myColors)+
      theme_cowplot()+
      theme(
        plot.background = element_rect(fill = 'white', color = NA),
        axis.text.x = element_text(angle = 45, vjust = 1, margin = margin(t = 15)),
        strip.text = element_text( hjust = 0),
        strip.background = element_blank(),
        strip.clip = "off",
        panel.border = element_rect(colour = custom_palette['main'], fill = NA, linewidth = 0.8),
      ) +
      custom_theme
    
    
  } else {

    # Faceted or Single Plot
    stan_labels <- c("TRUE" = "Standardised", "FALSE" = "Unstandardised")
    p <-  ggplot(index, aes(x = level, y = mean, group = is_stan)) +
      geom_ribbon(aes(ymin = Lower, ymax = Upper), 
                  data = filter(index, is_stan),
                  fill = custom_palette[['main']], color = NA, alpha = 0.1) +
      geom_line(aes(linetype = is_stan, colour = is_stan)) +
      geom_point(aes(shape = is_stan, colour = is_stan), size = 2) +
      labs(x = "Fishing year", y = "Index") +
      scale_shape_manual(values = c('TRUE' = 16, 'FALSE' = 1),
                         labels = stan_labels) +
      scale_colour_manual(values = c('TRUE' = custom_palette[['main']], 'FALSE' = lighten),
                          labels = stan_labels) +
      scale_linetype_manual(
        values = c('TRUE' = "solid", 'FALSE' = "dashed"),
        labels = stan_labels) +
      scale_y_continuous(limits = function(x) c(0, max(pretty(x))), 
                        expand = c(0, 0))+
      
      # For Binomial index we show both probabilities and relative index
      (if(component=='Binomial') {

        list( 
          # Separator line between facets 
          geom_hline(
            data = filter(index, is_scaled == FALSE), 
            aes(yintercept = -Inf), 
            color = custom_palette['main'], 
            linewidth = 0.5
          ),
          # Horisontal line for index  =1
          geom_hline(data = filter(index, is_scaled == TRUE), aes(yintercept=1), linetype = "22", color = lighten, linewidth = 0.25),
          facet_wrap(~is_scaled, ncol = 1, scales = "free_y", 
                      labeller = as_labeller(c(
                        'FALSE' = "Binomial - Probabilities",
                        'TRUE'   = "Relative Index for Occurrence of Catch"
                      ))),
          theme(legend.margin = margin(t = 0, b = -35))

        )
        
        # For combined index we show all three indices
      } else if (component=="Combined"){
        # facet option  
        list(
          # Separator line between facets 
          geom_hline(data = filter(index, Index != 'Positive'), aes(yintercept = -Inf), color = custom_palette['main'], linewidth = 0.5),
          # Horisontal line for index  =1
          geom_hline(yintercept=1, linetype = "22", color = lighten, linewidth = 0.25),
          facet_wrap(~Index, scales = 'free_y',ncol=1),
          guides(colour = "none", shape = "none", linetype = "none"),
          theme(panel.border = element_blank())
        )
        
      } else {
        list(
        geom_hline(yintercept=1, linetype = "22", color = lighten, linewidth = 0.25)
        )
      }) +
      theme_cowplot()+
    theme(
        axis.text.x = element_text(angle = 45, vjust = 1, margin = margin(t = 15)),
        legend.direction = "horizontal",
        legend.position = "top",
        legend.justification = "right",
        legend.title = element_blank(),
        legend.background = element_rect(fill = "transparent", color = NA),
        strip.text = element_text( hjust = 0),
        strip.clip = "off",
        plot.background = element_rect(fill = 'white', color = NA),
        panel.border = element_rect(colour = custom_palette['main'], fill = NA, linewidth = 0.8),
        ) +
    custom_theme +
      theme(legend.margin = margin(t = 0, b = legend.margin.b), legend.key.width = unit(3.5, 'lines'))
  }
  
  return(p)
}



## Divergence metrics comparing a current index with a previous one. Defined at
## package level (not exported) so tests/testthat/test-divergence.R can check
## them against known values; they were previously nested in compare_indices().
level_divergence = function(current, last) {
  1-sum(abs(current-last), na.rm = T)/sum(pmax(current, last), na.rm = T)
}

trend_divergence <- function(current, last, level, mode = "overlap") {
  
  df <- data.frame(cur = current, lst = last, lvl = level)
  
  # If calculating for overlapping period: Removes any row where either series is NA 
  if (mode == "overlap")   df <- na.omit(df)
     
  smooth_cur  <- predict(loess(cur ~ lvl, data = df, span = 0.9, control = loess.control(surface = "direct"), na.action = na.omit),
  newdata = data.frame(lvl = df$lvl))
  smooth_last <- predict(loess(lst ~ lvl, data = df, span = 0.9, control = loess.control(surface = "direct"), na.action = na.omit),
   newdata = data.frame(lvl = df$lvl))
  
  d_cur  <- diff(smooth_cur)
  d_last <- diff(smooth_last)
  
  # Create exponential weights. We want the last year to be the heaviest.
  weights <- exp(seq(0, 1, length.out = length(d_cur)))

  # Compare the "energy" and direction of the slopes
  1 - sum(weights*abs(d_cur - d_last), na.rm = TRUE) / (sum(weights*pmax(abs(d_cur), abs(d_last)), na.rm = TRUE)+0.01)

  }

#' Plot multiple CPUE indices for comarison
#'
#' Standardises and visualises multiple CPUE time series on a single plot. Supports 
#' geometric mean normalisation over a common overlap period or a -1 to 1 
#' min-max scaling for ENSO-style comparisons.
#'
#' @param cidx A named list of data frames containing the primary CPUE indices.
#' @param CPUE_set Character vector. The names of the elements in \code{cidx} to be plotted.
#' @param component Character vector. The specific \code{Index} type (e.g., 'Positive', 
#'   'Binomial', 'Combined') to extract from each set. Defaults to 'Positive'.
#' @param alt_CPUE1 Optional data frame. An additional index to include in the comparison.
#' @param componentAlt1 Character string. The \code{Index} type to extract from \code{alt_CPUE1}.
#' @param series_alt Character string. The legend label for \code{alt_CPUE1}.
#' @param alt_CPUE2 Optional data frame. A second additional index to include.
#' @param componentAlt2 Character string. The \code{Index} type to extract from \code{alt_CPUE2}.
#' @param series_alt2 Character string. The legend label for \code{alt_CPUE2}.
#' @param normalise_ENSO Logical. If \code{TRUE}, uses min-max scaling to bound data 
#'   between -1 and 1. If \code{FALSE}, uses geometric mean scaling relative to the 
#'   overlap period. Defaults to \code{FALSE}.
#' @param uncert Logical. If \code{TRUE}, adds uncertainty bars.
#' @param seriesname_main Optional character string, appended to the legend label
#'   of the primary series when \code{alt_CPUE1} is given, e.g. \code{"(reproduced)"}
#'   gives "2013 (reproduced)". By default the primary series is labelled with its
#'   final year alone.
#'
#' @details 
#' The function identifies the "overlap period"—the years common to all included 
#' series—and calculates a geometric mean for each series based only on those years. 
#' This ensures that the relative trends are comparable even if the time series 
#' have different start or end years.
#' 
#' @return A \code{ggplot2} object.
#' 
#' @import dplyr
#' @import ggplot2
#' @importFrom cowplot theme_cowplot 
#' @importFrom ggrepel geom_text_repel
#' @export

compare_indices <- function(cidx, 
                            CPUE_set, 
                            alt_CPUE1 = NULL, 
                            series_alt1 = NULL,
                            seriesname_alt1 = NULL,
                            alt_CPUE2 = NULL, 
                            series_alt2 = NULL,
                            seriesname_alt2 = NULL,
                            normalise_ENSO = FALSE,
                            uncert=F,
                            custom_theme = NULL, 
                            custom_palette = default_palette,
                            seriesname_main = NULL){
                        
    
  # helper function to filter idx and add idx rescaled between -1 and 1.
process_idx <- function(idx, series_set = NULL) {
    # Baselines written by older Ginflu versions name the value column `median`
    # (and Lower/Upper bounds); current versions name it `mean`. Accept both,
    # otherwise `mean` below resolves to base::mean and min() fails.
    if (!"mean" %in% names(idx) && "median" %in% names(idx)) {
      idx <- dplyr::rename(idx, mean = median)
    }
    idx %>% 
    filter(
      if ("is_stan" %in% names(idx)) is_stan else TRUE,
      if ("is_scaled" %in% names(idx)) is_scaled else TRUE,
      if ("Series" %in% names(idx) && !is.null(series_set)) Series %in% series_set else TRUE,
      tolower(Index) == selected_idx
    ) %>%
    
    # Safely group by Series only if it exists; otherwise do nothing
    group_by(across(any_of("Series"))) %>%
    
    # Apply rescaling
    mutate(index.norm = 2 * ((mean - min(mean, na.rm = TRUE)) / 
                             (max(mean, na.rm = TRUE) - min(mean, na.rm = TRUE))) - 1)
  }
    
  indices <- process_idx(cidx, CPUE_set)
  
  # Primary series labelled by its final year, plus seriesname_main if given.
  # Both divergence measures below are symmetric in the two series, so the
  # label (which sets the column order) does not change them.
  main_label <- function(yr) {
    if (is.null(seriesname_main)) as.character(yr) else paste(yr, seriesname_main)
  }
  if(!is.null(alt_CPUE1)) indices <- bind_rows(
    indices %>%
     mutate(Series = main_label(max(level))), 
    process_idx(alt_CPUE1, series_alt1) %>% 
      mutate(Series = paste(as.character(max(level)), seriesname_alt1))) %>%
    arrange(Series)
    
  
  if(!is.null(alt_CPUE2)) indices <- bind_rows(
    indices,
    process_idx(alt_CPUE2) %>%
    mutate(Series = paste(as.character(max(level)), seriesname_alt2))) %>% 
    arrange(Series)
    
  overlap <- indices %>%
    group_by(Series, Index) %>%
    summarise(min_y = min(level),
              max_y = max(level), 
              .groups = "drop") %>%
    summarise(start = max(min_y), 
              end = min(max_y))
  
  indices <- indices %>%
    group_by(Series, Index) %>%
    mutate(
      # Calculate gmean only on the subset that falls in the overlap
      gmeans = gmean(mean[level >= overlap$start & level <= overlap$end]),
      index  = mean / gmeans,
      Lower = Lower / gmeans,
      Upper = Upper / gmeans,
      # move reporudced series to 2nd positon to keep colours consistent
      Series = forcats::fct_relevel(Series, grep("reproduced", unique(Series), value = TRUE), after = 1)
    ) %>%
    rename(`Index type` = Index)
  
  
  #  ----- Time series stats -----
  # _______________________________________________________________________________
if(!is.null(alt_CPUE1)) {
  

  series_stats <- indices %>%
    ungroup() %>%
    select(level, Series, index) %>%
          
    pivot_wider(names_from = Series, values_from = index) %>%
    rename(this_idx = 2, alt_idx = 3) %>%
    arrange(level) %>%
    summarise(
      Level_Div = level_divergence(this_idx, alt_idx),
      Trend_Div_Overlap = trend_divergence(this_idx, alt_idx, level, mode = "overlap"),
      Trend_Div_Full = trend_divergence(this_idx, alt_idx, level, mode = "full")
    )

} else {series_stats <- NULL}
  
 # ------ Plotting code -----------
  
  y_col_name <- if (normalise_ENSO)  "index.norm" else "index"
  myColors <- if(is.null(alt_CPUE1)) {
    unname(custom_palette[c( 'extra2', 'extra1', 'current', 'extra3', 'extra4', 'extra5')])
    } else {
      unname(custom_palette[c( 'previous',  'current', 'extra4')])
    }
    
  n_series <- length(unique(indices$Series))

  # ggplot2 >= 4 errors when a manual scale has fewer colours than levels, so
  # extend the palette by interpolation when more series are compared than it has
  # colours (e.g. all event and daily series of a multispecies stock).
  if (n_series > length(myColors)) {
    myColors <- grDevices::colorRampPalette(myColors)(n_series)
  }
  
  
  g <- ggplot(indices, aes(level, 
                           y = .data[[y_col_name]],
                           ymin = Lower,
                           ymax = Upper,
                           linetype = `Index type`,
                           col = Series, 
                           group = interaction(Series, `Index type`))) +
    
    # Conditional Layers
    ( if (normalise_ENSO){
      scale_y_continuous("CPUE index", limits = c(-1.1, 1.1))
    } else {
      list(
        scale_y_continuous("CPUE index", limits = c(0, NA)),
        geom_hline(yintercept=1, linetype='22', color = custom_palette['main'], linewidth = 0.25),
        if(uncert)  geom_linerange()
      )
    }) +
    geom_line() +
    
    # add points, different shapes are only uysed for multispecies (non accepted series should have crossed out point). 
    {
    if ("is_reference" %in% names(indices)) {
      
      # If the column exists, map it to shape and apply  pch values
      list(
        geom_point(aes(shape = as.character(is_reference)), size = 2),
        scale_shape_manual(values = c("TRUE" = 19, "FALSE" = 13), 
        labels = c("TRUE" = "Reference index", "FALSE" = "Non-reference index"))
      )
      
    } else {
      
      # If it doesn't exist, just draw normal solid dots and no shape legend
      geom_point(size = 2)
      
    }
  } +
    scale_x_continuous("Fishing year", breaks = unique(indices$level)) +
    scale_y_continuous("Index", limits = function(x) c(0, max(pretty(x))), 
    expand = c(0, 0))+
    scale_color_manual(values = myColors) +
    theme_cowplot() +
    theme(axis.text.x = element_text(vjust = 1, hjust = 1, angle = 45, margin = margin(t = 15)),
          panel.grid.major = element_line(colour = custom_palette['grid']),
          legend.position = "bottom",
          legend.direction = "vertical") +
    custom_theme
  
  # Legend options: 
  # a) do not show linetype legend if there is only one type
  if (length(unique(indices$`Index type`)) == 1) {
    # number of cols is 2 for 4+ series, and one row otherwise
    g <- g +guides(linetype = "none", colour = guide_legend(ncol = min(n_series, 2 + (n_series == 3))))
    
  }  else {
  
  # If there are multiple index types, show the linetype legend, but force the points (shapes) to be invisible inside it
  g <- g + guides(
    linetype = guide_legend(override.aes = list(shape = NA))
  )
    
}
  # Hide shape legend if there is no variation in reference status (i.e., all series are either reference or non-reference)
  isref_legend <- "is_reference" %in% names(indices) && FALSE %in% indices$is_reference
  if (!isref_legend) {
  g <- g + guides(shape = "none")
}

  g@meta$series_stats <- series_stats

  return(g)
  
  }

#' Plot Status of the stock 
#'
#' Generates a multi-panel plot showing CPUE indices relative to reference levels (if exist), 
#' removals, and relative exploitation rates.
#'
#' @param cidx A list of CPUE index data frames generated with get_index().
#' @param CPUE_set Character vector of series names to include.
#' @param component Character vector of index components, one of c('BInomial', 'Positive', 'Combined').
#' @param ref_period Numeric vector of years for the reference period.
#' @param period_type Reference type one of c('target', 'soft_limit', 'hard_limit').
#' @param ref_series Index of the reference series in `CPUE_set`.
#' @param ref_index The name of the reference index component, one of c('BInomial', 'Positive', 'Combined').
#' @param removals_data Data frame of removals.
#' @param plot_exploitation Logical; if TRUE, includes the exploitation rate panel.
#' @param cpue_smooth Logical; applies loess smoothing to the CPUE.
#' @param bmsy_proxy Numeric proxy value (default 40).
#'
#' @return A patchwork ggplot object.
#' @importFrom cowplot theme_cowplot 
#' @importFrom scales label_percent 
#' @export

plot_sos <- function(cidx, 
                     CPUE_set, 
                     ref_period=NULL, 
                     period_type='target', 
                     ref_series, 
                     # ref_index = 'Positive', 
                     removals_data = NULL, 
                     plot_exploitation = TRUE, 
                     cpue_smooth = FALSE, 
                     bmsy_proxy = 40,
                    ref_mean_type = 'geometric',
                  custom_theme = NULL, 
                  custom_palette = default_palette
                ){
  
  ref_mean <- function(x) {
    if (ref_mean_type == 'geometric') {
      rmean <- gmean(x)
    } else if (ref_mean_type == 'arithmetic') {
      rmean <- mean(x)
    }
    return(rmean)
  }
  
  indices <- cidx %>% 
    filter(is_stan, is_scaled, Series %in% c(CPUE_set, ref_series), tolower(Index)==selected_idx) %>%
    mutate(is_ref = (Series == ref_series))
  
  overlap <- indices %>%
    group_by(Series, Index) %>%
    summarise(min_y = min(level),
              max_y = max(level), 
              .groups = "drop") %>%
    summarise(start = max(min_y), 
              end = min(max_y))
  
  indices <- indices %>%
    group_by(Series, Index) %>%
    mutate(
      # Calculate gmean only on the subset that falls in the overlap
      gmeans = gmean(mean[level >= overlap$start & level <= overlap$end]),
      index  = mean / gmeans,
      Lower  = Lower / gmeans,
      Upper  = Upper / gmeans
    ) 
  #_____________________________________________________________________________
  # Stock status plot
  #_____________________________________________________________________________
  
  g1 <- ggplot(indices, aes(level, index, group = interaction(Series,Index), linetype = Index, color = is_ref))
  
  
  if(!is.null(ref_period)){
    
    # Extract reference index
    this_idx <-indices[indices$is_ref,]
    
    # Smooth it if desired, subset to ref period only
    if (cpue_smooth) {
      ll      <- loess(index~level, data=this_idx)
      ref_vals <- ll$fitted[this_idx$level %in% ref_period]
    } else {
      ref_vals <- this_idx$index[this_idx$level %in% ref_period]
    }
    
    ref_mult <- case_when(
      period_type == 'target' ~ 1,
      period_type == 'soft_limit' ~ bmsy_proxy/20,
      period_type == 'hard_limit' ~ bmsy_proxy/10
    )
    
        
    # Caculate index versus target %
    currentIdx <- this_idx$index[which.max(this_idx$level)]
    
    # Calculate base value
    b <- ref_mean(ref_vals) * ref_mult
    idxVsTarget <- scales::percent(currentIdx / b)
   
    # Calculate stock status indicator:
   below_target <- currentIdx < b
    
    
    # Calcuate last year of status change
  statusChange <- this_idx %>%
      arrange(level) %>%
      mutate(crossed = (index >= b) != (lag(index) >= b) |
              (index >= b*20/bmsy_proxy) != (lag(index) >= b*20/bmsy_proxy) |
              (index >= b*10/bmsy_proxy) != (lag(index) >= b*10/bmsy_proxy)) %>%
      filter(crossed) %>%                     
      pull(level) %>%                        
      last()

    # Create a dataframe for the reference lines to map them in aes()
    ref_lines_df <- data.frame(
      y_vals = b * c(1, 20/bmsy_proxy, 10/bmsy_proxy),
      limit_type = factor(
        c("Target", "Soft Limit", "Hard Limit"), 
        levels = c("Target", "Soft Limit", "Hard Limit") 
      )
    )
    # Add B10, B20, B40 and reference period to the plot
    g1 <- g1 + 
      geom_hline(
        data = ref_lines_df,
        aes(yintercept = y_vals, linewidth = limit_type),
        color = c("seagreen", "orange", "tomato"), 
        linetype = c(5, 2, 4),
        inherit.aes = FALSE
      ) +
      scale_linewidth_manual(
        name = "Reference Limits", 
        values = c("Target" = 0.5, "Soft Limit" = 0.5, "Hard Limit" = 0.5), 
        guide = guide_legend(keywidth = unit(3.5, "lines"),
        override.aes = list(
          color = c("seagreen", "orange", "tomato"), 
          linetype = c(5, 2, 4)
        ))
      ) +
      geom_vline(xintercept = range(ref_period), linetype = '22', col = custom_palette['ref'])
  }
  
  # Set colours for plotting sreries: black for reference, grey for the rest.
  series_colors <- setNames(
  ifelse(indices$is_ref, custom_palette['main'], custom_palette['band']), 
  indices$Series
  )

  # Add indices to the plot  
  g1 <- g1 +
    
    # Layer 1: Background (All non-reference series)
    geom_line(data = filter(indices, !is_ref), aes(color = Series)) +
    geom_point(aes(color = Series), size = 2)+
    
    # Layer 2: Foreground (The reference series only)
    geom_line(data = filter(indices, is_ref), aes(color = Series)) +
    geom_linerange(data = filter(indices, is_ref), aes(ymin = Lower, ymax = Upper, color = Series), linewidth = 0.5) +
    
    scale_color_manual(name = "Series", values = series_colors) +
    scale_y_continuous('CPUE index', limits = function(x) c(0, max(pretty(x))), 
                        expand = c(0, 0)) +
    scale_x_continuous( breaks=unique(indices$level),limits=range(unique(indices$level))) +
    theme_cowplot() +
    theme(panel.grid.major = element_line(colour = 'grey90')) +
    (if(plot_exploitation && !is.null(removals_data)){
      list(
        xlab('') ,  
        custom_theme, 
        theme(axis.text.x = element_blank())
      )
    } else{
      list(
        coord_cartesian(clip = "off"),
        xlab('Fishing year') , 
        theme(axis.text.x = element_text(angle = 45, vjust = 1, margin = margin(t = 15)),
              plot.margin = margin(t = 50, r = 5, b = 5, l = 5),
              legend.position = "top",        
              legend.box = "horizontal"),
              custom_theme
      )
    }) 
   
  
  # no legend for linetype if there is only one type
  if (length(unique(indices$Index)) == 1) {g1 <- g1 +  scale_linetype(guide = 'none') }
  # no legend for colour if we only plot reference series
  if (length(unique(indices$Series)) == 1 & !is.null(removals_data)) { g1 <- g1 + guides(color = 'none') }
  
  if (cpue_smooth) {g1 <- g1 + geom_smooth(data = this_idx, aes(x=level, y=index))}
  
  # If no removals data, we exit here
  if(is.null(removals_data)) { plot_out <- g1 +guides(linewidth = 'none')}
  
  else {
  
  #_____________________________________________________________________________
  # If have removals data: Removals plot and Exploitation rate plot
  #_____________________________________________________________________________
  
  removals <- removals_data %>%
    mutate(level = as.integer(fishyear),
           removals = gwt/1000) %>%
    dplyr::select(-fishyear, -gwt) %>%
    inner_join(indices, by = c('level')) %>%
    mutate(erate = removals/index,
           erate = erate/gmean(erate))
  
  # --- Removals plot ---
  
  g2 <- ggplot(removals,aes(level, removals))  +
    scale_y_continuous('Removals (t)', limits = function(x) c(0, max(pretty(x))), 
                        expand = c(0, 0)) +
    scale_x_continuous( breaks=unique(removals$level),limits=range(unique(removals$level))) +
    geom_line(color = custom_palette['main'])+
    geom_point(color = custom_palette['main'], size = 2)+
    xlab('') +
    theme_cowplot() +
    custom_theme +
    theme(axis.text.x = element_blank()) 

  # --- Exploitation rate plot ---
  if (plot_exploitation) {
    
    
    g3 <- ggplot(data = removals %>% filter(is_ref), aes(x=level, y=erate))  +
      scale_x_continuous('Fishing year',breaks=unique(removals$level),limits=range(unique(removals$level))) +
     # scale_x_continuous('Fishing year')+
      scale_y_continuous('Relative exploitation rate', limits = function(x) c(0, max(pretty(x))), 
                          expand = c(0, 0)) +
      geom_line(color = custom_palette['main'])+
      geom_point(color = custom_palette['main'], size = 2)+
      theme_cowplot() +
      coord_cartesian(clip = "off") +
      theme(axis.text.x = element_text(angle = 45, vjust = 1, margin = margin(t = 15))) +
      custom_theme +
      if(!is.null(ref_period)){
        geom_hline(yintercept=ref_mean(removals$erate[ removals$is_ref & removals$level %in% ref_period])/ref_mult,
                   linetype='longdash', col='seagreen')
      } 
        
    
    # three plots
    if(missing(custom_theme)){
      plot_combined <- (g2 / g1 / g3) + 
      plot_layout(guides = "collect") + 
      plot_annotation(tag_levels = list(c("(a)", "(b)", "(c)"))) & 
      theme(panel.grid.major = element_line(colour = 'grey90'),
            plot.tag.position = c(0.06, 1.15),
            legend.position = 'right',
            plot.margin = margin(t = 20, r = 2, b = 2, l = 2))

    } else {
    g1 <- g1 +
  labs(tag = "(b)") +
  theme(plot.tag.position = c(-0.02, 1.12))

g2 <- g2 +
  labs(tag = "(a)") +
  theme(plot.tag.position = c(-0.02, 0.91))

g3 <- g3 +
  labs(tag = "(c)") +
  theme(plot.tag.position = c(-0.02, 1.12))

    plot_combined <- (g2 / g1 / g3) + 
      plot_layout(guides = "collect")  & 
      theme(legend.position = "top", 
            legend.justification = "right",       
            legend.box = "horizontal",               
            panel.grid.major = element_line(colour = custom_palette['grid']),
            plot.margin = margin(t = 10, r = 2, b = 2, l = 10))
    }
    
    # two plots
    } else {
    plot_combined <- (g2 / g1) + 
      plot_layout(guides = "collect") + 
      plot_annotation(tag_levels = list(c("(a)", "(b)", "(c)"))) & 
      theme(legend.position = "top",        
            legend.box = "horizontal",
            panel.grid.major = element_line(colour = custom_palette['grid']),
            plot.tag.position = c(0.06, 1.1),
            plot.margin = margin(t = 20, r = 2, b = 2, l = 2))
  }
  
    plot_out <- plot_combined
}
  if(!is.null(ref_period)){
  plot_out@meta$below_target <- below_target
  plot_out@meta$idxVsTarget <- idxVsTarget
  plot_out@meta$statusChange <- statusChange  
  }

  return(plot_out)
  }

#' Caption caveat for years whose variance was not estimable
#'
#' \code{get_index()} drops year effects with a very high variance (see its \code{max_se}). A year
#' dropped from the occurrence component still has a combined index, equal to the positive index,
#' whose plotted interval then understates the true uncertainty. This returns a red sentence saying
#' so, to append to the caption of any plot of the index that shows intervals. Flagged years with no
#' plotted value (dropped from the component shown) are named in a second sentence.
#'
#' @param index An index as returned by \code{get_index()}, or the \code{cidx} table written from
#'   it. Rows are flagged by a logical column \code{variance_estimable}; a table without the
#'   column (older indices) has no flagged years.
#' @param series Series name used in the sentence. Defaults to the \code{Series} column when
#'   present (one sentence per series).
#' @param format \code{"html"} (red span, for the review app and Quarto/Typst captions),
#'   \code{"latex"} (\code{\\textcolor\{red\}}) or \code{"plain"}.
#' @param component Keep only rows of these \code{Index} values (for example \code{"Binomial"} for the
#'   occurrence plot, \code{"Positive"} for the positive plot).
#' @return A character string beginning with a space, or \code{""} when no year is flagged.
#' @export
variance_caveat <- function(index, series = NULL, format = c("html", "latex", "plain"), component = NULL) {
  format <- match.arg(format)
  if (is.null(index) || !"variance_estimable" %in% names(index)) return("")
  index <- as.data.frame(index)
  if (!is.null(component) && "Index" %in% names(index)) index <- index[index$Index %in% component, , drop = FALSE]
  index <- index[!is.na(index$variance_estimable) & !index$variance_estimable, , drop = FALSE]
  if (!nrow(index)) return("")
  if (is.null(series)) series <- if ("Series" %in% names(index)) as.character(index$Series) else NA_character_
  if (length(series) == 1L) series <- rep(series, nrow(index))
  # A flagged year has a plotted standardised value if a standardised row of it is not NA. The long
  # format drops the NA rows, so a year dropped from the component has only unstandardised rows.
  has_value <- !is.na(index$mean) & (if ("is_stan" %in% names(index)) index$is_stan %in% TRUE else TRUE)
  yr_txt <- function(yrs) {
    yrs <- unique(as.character(yrs))
    if (length(yrs) == 1L) paste("year", yrs) else
      paste("years", paste(yrs[-length(yrs)], collapse = ", "), "and", yrs[length(yrs)])
  }
  sentence <- function(yrs, s, kind) {
    where <- if (!is.na(s)) paste0(" in series ", s) else ""
    paste0("For ", yr_txt(yrs), where, ", the variance was not estimable, and ",
           if (kind == "value") "the plotted variance therefore underestimates the true variance."
           else "the standardised index for the year is therefore not plotted.")
  }
  parts <- character()
  for (s in unique(series)) {
    sel <- if (is.na(s)) is.na(series) else (!is.na(series) & series == s)
    if (any(sel & has_value)) parts <- c(parts, sentence(index$level[sel & has_value], s, "value"))
    omitted <- setdiff(as.character(index$level[sel & !has_value]), as.character(index$level[sel & has_value]))
    if (length(omitted)) parts <- c(parts, sentence(omitted, s, "omitted"))
  }
  if (!length(parts)) return("")
  txt <- paste(parts, collapse = " ")
  txt <- switch(format,
                html  = paste0("<span style=\"color:red\">", txt, "</span>"),
                latex = paste0("\\textcolor{red}{", txt, "}"),
                plain = txt)
  paste0(" ", txt)
}
