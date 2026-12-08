# Retained from stopping probability plot and avg price plot generator.r; see docs/SOURCE_MANIFEST.csv and the author review diffs.
source("EmpiricalAnalysis/empirical price summary.r")
library(dplyr)
library(tidyr)
library(ggplot2)
library(grid)
library(jsonlite)
library(gridExtra)
library(patchwork)
json_data <- readLines("ExperimentPrograms/generateTrials_sineWave.js") 

json_string <- sub("allseqs = ", "", json_data)

parsed_data <- fromJSON(json_string)

increaseTroughPriceSeqDF = data.frame(matrix(ncol = 10))
decreaseTroughPriceSeqDF = data.frame(matrix(ncol = 10))
for (i in 1:nrow(parsed_data$increasTrough)) {
    increaseTroughPriceSeqDF[i,] = parsed_data$increasTrough[[2]][[i]]
    decreaseTroughPriceSeqDF[i,] = parsed_data$decreasTrough[[2]][[i]]
}
mean(unlist(increaseTroughPriceSeqDF))
mean(unlist(decreaseTroughPriceSeqDF))
createMeanAcceptPricePlot = function(SsMeanPriceDF, OptimalmeanPriceDF, MeanPriceAllTicket, WholePriceSeqs, plot_title, PriceMin, PriceMax ){
    OptimalMeanPrice = OptimalmeanPriceDF$MeanAcceptPrice[1]
    SsMeanPrice = mean(SsMeanPriceDF$MeanAcceptPrice)
    set.seed(42)
    RdnAvgPrice <- replicate(10000, {
        idx <- sample(1:10, 50, replace = TRUE)
        row_idx <- 1:50
        prices <- sapply(1:50, function(i) WholePriceSeqs[row_idx[i], idx[i]])
        mean(prices, na.rm = TRUE)
    })
    MeanRdnPriceAllTicket = mean(RdnAvgPrice, na.rm = TRUE)
    SDRdnPriceAllTicket = sd(RdnAvgPrice, na.rm = TRUE)
    print(paste0("Random Agent's Mean Price: ", MeanRdnPriceAllTicket))
    print(paste0("Random Agent's SD Price: ", SDRdnPriceAllTicket))
    hist_max <- max(table(cut(SsMeanPriceDF$MeanAcceptPrice, breaks = seq(PriceMin, PriceMax, by = 25))))
    density_max <- max(density(RdnAvgPrice)$y)
    scale_factor <- hist_max / density_max

    p = ggplot(SsMeanPriceDF, aes(x=MeanAcceptPrice)) + 
        geom_histogram(aes(fill = "Participants"), position="dodge", binwidth = 25, color = "black") +
        geom_vline(aes(xintercept = OptimalMeanPrice, color = "Optimal"), 
                   linetype = "dashed", size = 1) +
        geom_line(data = {
            density_data <- density(RdnAvgPrice)
            data.frame(x = density_data$x, y = density_data$y * scale_factor)
        }, aes(x = x, y = y, color = "Random"), 
        linetype = "dashed", size = 1.2) +
        scale_fill_manual(name = "", values = c("Participants" = "#1a369bea")) +
        scale_color_manual(name = "", values = c("Optimal" = "#c70404", "Random" = "black")) +
        scale_x_continuous(
            breaks = seq(PriceMin, PriceMax, by = 200),
            minor_breaks = seq(PriceMin, PriceMax, by = 100),
            limits = c(PriceMin, PriceMax)
        ) +
        scale_y_continuous(
            name = "Frequency",
            sec.axis = sec_axis(~ . / scale_factor, name = "Density")
        ) +
        labs(title=plot_title, x="Average Buying Price", y="Frequency")+
        guides(
            fill = guide_legend(override.aes = list(linetype = "blank")),
            color = guide_legend(override.aes = list(linetype = c("dashed", "dashed")))
        ) +
        theme(
            panel.background = element_blank(),
            panel.grid.major.y = element_line(color = "grey", linetype = "dashed"),
            plot.title = element_text(size = 18, face = "plain", hjust = 0.5, margin = margin(b = 15)),
            axis.line = element_line(color = "black"),
            axis.title = element_text(size = 18, color = "black", face = "bold"),
            axis.text = element_text(size = 16, color = "black"),
            axis.text.x = element_text(margin = margin(t = 10)),
            axis.text.y = element_text(size = 16),
            axis.title.y = element_text(margin = margin(r = 10)),
            legend.text = element_text(size = 14),
            legend.title = element_blank(),
            legend.background = element_rect(fill = "white"),
            legend.key.size = unit(0.4, "cm"),
            legend.key.width = unit(0.3, "cm"),
            legend.key.height = unit(0.3, "cm"),
            plot.background = element_rect(color = "black", fill = "white", size = 2)
        )
    return(p)
}

p1 = createMeanAcceptPricePlot(
    SsMeanPriceDF = increaseTroughMeanPrice,
    OptimalmeanPriceDF = increaseTroughMeanPrice_optimal,
    plot_title =  "Late Big Sale",
    WholePriceSeqs = increaseTroughPriceSeqDF, 
    PriceMin = 600,
    PriceMax = 1200) #+
summary(increaseTroughMeanPrice$MeanAcceptPrice)
mean(increaseTroughMeanPrice$MeanAcceptPrice)
sd(increaseTroughMeanPrice$MeanAcceptPrice)

p2 = createMeanAcceptPricePlot(
        SsMeanPriceDF = decreaseTroughMeanPrice,
        OptimalmeanPriceDF = decreaseTroughMeanPrice_optimal,
        plot_title =  "Early Big Sale",
        WholePriceSeqs = decreaseTroughPriceSeqDF,
        PriceMin = 600,
        PriceMax = 1200
    ) #+
mean(decreaseTroughMeanPrice$MeanAcceptPrice)
sd(decreaseTroughMeanPrice$MeanAcceptPrice)

combined_plot <- ggpubr::ggarrange(
    p2,
    p1,
    ncol = 2,
    nrow = 1,
    labels = c("A", "B"),
    font.label = list(size = 20, color = "black", face = "bold"),
    common.legend = TRUE,
    legend = "bottom"
)
ggsave("EmpiricalAnalysis/results/Figures/Mean Accept Price - both.png", plot = combined_plot, width = 12, height = 6, dpi = 300, device = "png")
