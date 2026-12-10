library(ggplot2)

## Load the sine wave functions
source("trialGeneration/sineWaveFunctions.R")

## Create price distribution plot without threshold
create_plot_without_threshold <- function(positions, mu_list, sd_list, mu_func, seq_len, title, y_limit, hline_value, output_file) {
  data <- data.frame(Position = positions, mu = mu_list, sdn = sd_list)
  
  plot <- ggplot(data, aes(x = Position, y = mu)) +
    geom_point(aes(shape = "Mean")) +
    geom_errorbar(aes(ymin = mu - sdn, ymax = mu + sdn), width = .2, position = position_dodge(.9)) +
    labs(x = "Week", y = "Price") +
    ylim(y_limit) +
    geom_hline(yintercept = hline_value, linetype = "dotted", col = "azure4") +
    ggtitle(title) +
    stat_function(fun = function(x) mu_func(x, seq_len = seq_len), aes(linetype = "Mean")) +
    theme(
      plot.margin = unit(c(1, 1, 1, 1), "cm"),
      panel.background = element_blank(),
      plot.title = element_text(size = 20, face = "bold", hjust = 0.5, margin = margin(b = 15)),
      axis.line = element_line(color = "black"),
      axis.title = element_text(size = 20, color = "black", face = "bold"),
      axis.text = element_text(size = 20, color = "black"),
      axis.text.x = element_text(margin = margin(t = 10)),
      axis.text.y = element_text(size = 12),
      axis.title.y = element_text(margin = margin(r = 10)),
      legend.position = c(0.8, 1.05),
      legend.text = element_text(size = 15),
      legend.margin = margin(t = 5, l = 5, r = 5, b = 5)
    ) +
    scale_linetype_manual("", values = c(1)) +
    scale_shape_manual("", values = c(16)) +
    guides(
      fill = guide_legend(
        keywidth = 1.2,
        keyheight = 1.2,
        default.unit = "cm"
      )
    )
  
  width_px = 1000
  height_px = width_px*0.6
  width_in <- width_px / 96
  height_in <- height_px / 96

  # Save the plot with fixed dimensions
  ggsave(output_file, plot = plot, width = width_in, height = height_in) # Adjust width and height as needed
}

# Condition: Decreasing Amplitude

## Environment Setup

SeqLen = 10

Positions = (1:SeqLen)

starting = 1000

muList = decreasTroughMuFunc(Positions, seq_len = SeqLen)

sdList = rep(max(abs(muList-starting)), SeqLen) 

title = "Price Pattern Plot Cond. D"

output_file = "SineWaveEnv_DecreasingAmplitude.png"

hline_value = 1000

## Output plotting

create_plot_without_threshold(Positions, muList, sdList, decreasTroughMuFunc, SeqLen, title, c(0,2000), hline_value, output_file)

# Condition: Increasing Amplitude

## Environment Setup

SeqLen = 10

Positions = (1:SeqLen)

starting = 1000

muList = increasTroughMuFunc(Positions, seq_len = nSteps)

sdList = rep(max(abs(muList-starting)), SeqLen) # I increase SD so the optimal solution won't always stop at 4th or 5th step

title = "Price Pattern Plot Cond. I"

output_file = "SineWaveEnv_IncreasingAmplitude.png"

hline_value = 1000

## Overview of Environment and Optimal Thresholds

create_plot_without_threshold(Positions, muList, sdList, increasTroughMuFunc, SeqLen, title, c(0,2000), hline_value, output_file)
