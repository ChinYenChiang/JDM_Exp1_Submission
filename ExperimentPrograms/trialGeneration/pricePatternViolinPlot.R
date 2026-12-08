library(ggplot2)

## Load the sine wave functions
source("ExperimentPrograms/trialGeneration/sineWaveFunctions.R")

create_violin_plot <- function(positions, mu_list, sd_list, title, y_limit, output_file, highlight_week = NA) {
  # Generate data points from normal distribution for each position
  data <- data.frame()
  
  for (i in 1:length(positions)) {
    position <- positions[i]
    mu <- mu_list[i]
    sd <- sd_list[i]
    
    # Generate a sequence of values around the mean
    values <- seq(mu - 2 * sd, mu + 2 * sd, length.out = 100)
    density <- dnorm(values, mean = mu, sd = sd)
    
    # Create a data frame for the current position
    color <- ifelse(!is.na(highlight_week) && position == highlight_week, "lightgoldenrod1", "skyblue2")
    position_data <- data.frame(Position = position, Price = values, Density = density, Color = color)
    data <- rbind(data, position_data)
  }
  
  # Create violin plot
  plot <- ggplot(data, aes(x = factor(Position), y = Price, weight = Density, fill = Color)) +
    geom_violin(trim = FALSE, width = .45, alpha = .6) +  # Set alpha for transparency, width for width of violins
    stat_summary(fun=mean, geom="point", size = 1.75, color = "#000000") +
    labs(x = "Week", y = "Price") +
    scale_y_continuous(
      breaks = seq(min(y_limit), max(y_limit), by = 100),
      limits = c(min(y_limit), max(y_limit))
    ) +
    ggtitle(title) +
    theme(
      plot.margin = unit(c(1, 1, 1, 1), "cm"),
      panel.background = element_blank(),
      panel.grid.major.y = element_line(color = "grey", linetype = "dashed"),
      plot.title = element_text(size = 14, face = "bold", hjust = 0.5, margin = margin(b = 15)),
      axis.line = element_line(color = "black"),
      axis.title = element_text(size = 14, color = "black", face = "bold"),
      axis.text = element_text(size = 14, color = "black"),
      axis.text.x = element_text(margin = margin(t = 10)),
      axis.text.y = element_text(size = 8),
      axis.title.y = element_text(margin = margin(r = 10)),
      legend.position = "none"
    )
  
  # Add color scale with transparency
  plot <- plot + scale_fill_manual(values = c("lightgoldenrod1" = scales::alpha("lightgoldenrod1", 0.6), "skyblue2" = scales::alpha("skyblue2", 0.6)))
  
  width_px = 500
  height_px = width_px * 0.8 # Aspect ratio of 4:5
  width_in <- width_px / 96
  height_in <- height_px / 96

  # Save the plot with fixed dimensions
  ggsave(file.path("ExperimentPrograms", output_file), plot = plot, width = width_in, height = height_in)
}

# Decreasing amplitude Plot

SeqLen = 10
Positions = 1:SeqLen
starting = 1000

muList = decreasTroughMuFunc(Positions, seq_len = SeqLen)
sdList = rep(max(abs(muList-starting)), SeqLen)

title = "Ticket Price Pattern"
output_file = "PricePatternViolinPlot_DecreasAmplitude.png"

## No highlight (all skyblue2)
create_violin_plot(Positions, muList, sdList, title, c(300, 1600), output_file, highlight_week = NA)

## Highlight Each week 
for (i in 1:SeqLen) {
  create_violin_plot(Positions, muList, sdList, title, c(300, 1600), paste0("PricePatternViolinPlot_decreasTrough_Step_",i,".png"), highlight_week = i)
}

# Increasing amplitude Plot

SeqLen = 10
Positions = 1:SeqLen
starting = 1000

muList = increasTroughMuFunc(Positions, seq_len = SeqLen)
sdList = rep(max(abs(muList-starting)), SeqLen)

title = "Ticket Price Pattern"
output_file = "PricePatternViolinPlot_IncreasAmplitude.png"

## No highlight (all skyblue2)
create_violin_plot(Positions, muList, sdList, title, c(300, 1600), output_file, highlight_week = NA)

## Highlight Each week 
for (i in 1:SeqLen) {
  create_violin_plot(Positions, muList, sdList, title, c(300, 1600), paste0("PricePatternViolinPlot_increasTrough_Step_",i,".png"), highlight_week = i)
}
