setwd("/Volumes/SEAGATE BAC/Mike Brenner/Analyses Hanjoong_Changes BETWEEN Backups HERE/Analyses FluoQ First Strong pMHC Attempt ")
library(tidyverse)
# if you cannot load tidyverse, install it first with this command 'install.packages("tidyverse")'
#data <- read.delim("20210722_15h42min_dataset.txt", sep = "\t")
data1 <- read.delim("20210727_16h43min_dataset_6th column cd2cd3.txt", sep = "\t")
data2 <- read.delim("20210727_16h35min_dataset_4uL pMHC 5th column.txt", sep = "\t")
#data3 <- read.delim("20210722_5h13min_dataset_WSU3.txt", sep = "\t")
#data4 <- read.delim("20210722_5h20min_dataset_Farage.txt", sep = "\t")
data <- rbind(data1, data2)

data$condition <- gsub("_.+", "", data$Experiment.ID)
data$slice <- data$time
# creat ID column for the slice of a cell
data$ROI.slice.ID <- paste0(data$ROI.ID, ".", data$slice)
#Exclude Cells slices which intensity value fall in the ctxb and Actin channel below the 5 % quantile
ggplot(data = subset(data, channel %in% c("ctxb channel", "actin channel")), aes(slice, Mean)) +
  geom_point() +
  facet_wrap(Experiment.ID ~ channel)
ROI.slices.exclude.ctxb <- subset(data, channel == "ctxb channel" & Mean <= quantile(subset(data, channel == "ctxb channel")$Mean, probs = c(0.05), na.rm = TRUE))$ROI.slice.ID
ROI.slices.exclude.actin <- subset(data, channel == "actin channel" & Mean <= quantile(subset(data, channel == "actin channel")$Mean, probs = c(0.05), na.rm = TRUE))$ROI.slice.ID
ROI.slices.exclude <- unique(append(ROI.slices.exclude.ctxb, ROI.slices.exclude.actin))
data <- subset(data, ! ROI.slice.ID %in% ROI.slices.exclude)

ggplot(data = subset(data, channel %in% c("ctxb channel", "actin channel")), aes(slice, Mean)) +
  geom_point() +
  facet_wrap(Experiment.ID ~ channel)

#Exclude Cells slices which Area in the ctxb and Actin channel fall below the 1 % quantile
ggplot(data = subset(data, channel %in% c("ctxb channel", "actin channel")), aes(slice, Area)) +
  geom_point() +
  facet_wrap(Experiment.ID ~ channel)
ROI.slices.exclude.ctxb <- subset(data, channel == "ctxb channel" & Area <= quantile(subset(data, channel == "ctxb channel")$Area, probs = c(0.01), na.rm = TRUE))$ROI.slice.ID
ROI.slices.exclude.actin <- subset(data, channel == "actin channel" & Area <= quantile(subset(data, channel == "actin channel")$Area, probs = c(0.01), na.rm = TRUE))$ROI.slice.ID
ROI.slices.exclude <- unique(append(ROI.slices.exclude.ctxb, ROI.slices.exclude.actin))
data <- subset(data, ! ROI.slice.ID %in% ROI.slices.exclude)
ggplot(data = subset(data, channel %in% c("ctxb channel", "actin channel")), aes(slice, Area)) +
  geom_point() +
  facet_wrap(Experiment.ID ~ channel)

#Exclude Cell ROIs which Pearson fall out of the range from -1 to 1
sub <- subset(data, grepl("Pearson", channel))
ggplot(data = subset(data, grepl("Pearson", channel)), aes(slice, Mean)) +
  geom_point() +
  facet_wrap(Experiment.ID ~ channel)
ROI.slices.exclude <- subset(sub, Mean < -1 | Mean > 1)$ROI.slice.ID
data <- subset(data, ! ROI.slice.ID %in% ROI.slices.exclude)
ggplot(data = subset(data, grepl("Pearson", channel)), aes(slice, Mean)) +
  geom_point() +
  facet_wrap(Experiment.ID ~ channel)

ggplot(data = subset(data, grepl("Pearson", channel)), aes(factor(slice), Mean, fill = condition)) +
  geom_boxplot() +
  facet_grid(channel ~ .) +
  scale_fill_brewer(palette = "Set1") +
  theme_bw(base_size = 12) +
  xlab("slice")
ggsave("Pearson_boxplot.pdf", width = 7, height = 7)

ggplot(data = subset(data, grepl("Pearson", channel)), aes(slice, Mean, colour = condition, fill = condition)) +
  geom_line(aes(group = ROI.ID), alpha = 0.2) +
  facet_grid(channel ~ .) +
  scale_fill_brewer(palette = "Set1") +
  scale_colour_brewer(palette = "Set1") +
  theme_bw(base_size = 12) +
  geom_smooth(stat = 'summary', fun.data = mean_se)
ggsave("Pearson_lineplot.pdf", width = 7, height = 7)

# in case you have multiple input files, you could do it the following way
#data1 <- read.delim("first_dataset.txt", sep = "\t")
#data2 <- read.delim("secound_dataset.txt", sep = "\t")
#data <- rbind(data1, data2)

