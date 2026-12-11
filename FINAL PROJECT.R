library(dplyr)
library(tidyr)
library(lme4)

layoffs1 <- read.csv("~/Downloads/archive/ai-layoffs-register.csv")

summary(layoffs1)
layoffs <- data.frame(layoffs1)
layoffs$Roles.counted2 <- ifelse(is.na(layoffs$Roles.counted), layoffs$Roles.reported..not.counted., layoffs$Roles.counted)
layoffs1$Roles.counted2 <- ifelse(is.na(layoffs1$Roles.counted), layoffs1$Roles.reported..not.counted., layoffs1$Roles.counted)
layoffs <- layoffs[!is.na(layoffs$Roles.counted2), ]
layoffs$Roles.counted2 <- as.numeric(layoffs$Roles.counted2)

unique(layoffs$Attribution)  
unique(layoffs$Job.families) 
colnames(layoffs)

print(layoffs$X..of.workforce)

layoffs$X..of.workforce2 <- c(
  "5%",        # [1] about 5%
  "6%",        # [2] up to about 6%
  "10%",       # [3] about 10%
  "15%",       # [4] about 15%
  NA,          # [5] blank
  "37%",       # [6] about 37%
  "7%",        # [7] about 7%
  "14%",       # [8] about 14%
  "4%",        # [9] about 4%
  "15%",       # [10] approximately 15%
  "7%",        # [11] about 7%
  "50%",       # [12] half the workforce
  "3%",        # [13] about 3%
  "24%",       # [14] up to about 24%
  "20%",       # [15] 20%
  "25%",       # [16] just under a quarter = 25%
  NA,          # [17] blank
  "30%",       # [18] about 30%
  "16%",       # [19] roughly up to 16%
  NA,          # [20] blank
  NA,          # [21] blank
  NA,          # [22] blank
  "12%",       # [23] about 12%
  "20%",       # [24] about 20%
  NA,          # [25] blank
  "9%",        # [26] about 9%
  "10%",       # [27] about 10%
  "3%",        # [28] ~3%
  NA,          # [29] blank
  NA,          # [30] blank
  NA,          # [31] blank
  "15%",       # [32] approximately 15%
  NA,          # [33] blank
  "13%",       # [34] about 13%
  "12%",       # [35] approximately 12%
  "20%",       # [36] approximately 20%
  "13%",       # [37] approximately 13%
  NA,          # [38] blank
  "6%",        # [39] about 6%
  "32%",       # [40] ~32%
  "10%",       # [41] approximately 10%
  "7%",        # [42] ~7%
  "7.5%",      # [43] about 7.5%
  "20%",       # [44] 20%
  "20%",       # [45] ~20%
  "20%",       # [46] ~20%
  NA,          # [47] blank
  NA,          # [48] blank
  "1.6%",      # [49] ~1.6%
  "15%",       # [50] 15%
  "33%",       # [51] ~one-third = 33%
  "7.5%",      # [52] about 7% to 8% = 7.5%
  "2.1%",      # [53] ~2.1%
  "33%",       # [54] up to ~90 roles (~one-third) = 33%
  "3%",        # [55] ~3%
  NA,          # [56] blank
  "12%",       # [57] about 12%
  "30%",       # [58] about 30%
  "15%",       # [59] nearly 15%
  "6%",        # [60] ~90 roles (~6%)
  "7%",        # [61] ~7%
  NA,          # [62] blank
  NA,          # [63] blank
  "12.5%",     # [64] up to 400 of 3,200 = 12.5%
  "25%",       # [65] approximately 25%
  "40%",       # [66] about 40%
  "0.38%",     # [67] ~0.38%
  "15%",       # [68] approximately 15%
  NA,          # [69] blank
  "14%",       # [70] approximately 14%
  "20%",       # [71] about 20%
  "17%",       # [72] 17%
  NA,          # [73] blank
  "8.5%",      # [74] 7% to 10% = 8.5%
  "20%",       # [75] ~20%
  NA,          # [76] blank
  "8%",        # [77] approximately 8%
  "30%",       # [78] approximately 30%
  "20%",       # [79] about 20%
  NA,          # [80] blank
  "22%",       # [81] 22%
  "17%",       # [82] 17%
  "10%",       # [83] ~10%
  NA,          # [84] blank
  "15%",       # [85] more than 15%
  "5%",        # [86] about 5%
  NA,          # [87] blank
  "25%",       # [88] 25%
  "5%",        # [89] <5%
  "2.5%",      # [90] about 2.5%
  "0.05%",     # [91] ~0.05%
  "10%",       # [92] ~10%
  NA,          # [93] blank
  "20%",       # [94] approximately 20%
  NA,          # [95] blank
  "20%",       # [96] 20%
  "30%",       # [97] up to 30%
  "25%",       # [98] about a quarter = 25%
  "10%",       # [99] about 10%
  "24%",       # [100] approximately 24%
  "10%",       # [101] under 10%
  "25%",       # [102] approximately 25%
  "20%",       # [103] about 20%
  "8%",        # [104] 8%
  "14%",       # [105] 14%
  "20%",       # [106] 20%
  "25%",       # [107] about 25%
  "11%",       # [108] approximately 11%
  NA,          # [109] blank
  NA,          # [110] blank
  NA,          # [111] blank
  "10%",       # [112] less than 10%
  "30%",       # [113] nearly 30%
  NA,          # [114] blank
  "33%",       # [115] about one-third = 33%
  "5%",        # [116] about 5%
  "16.5%",     # [117] about 15% to 18% = 16.5%
  "6%",        # [118] 6%
  "0.5%",      # [119] about 0.5%
  "16%",       # [120] 16%
  "7%",        # [121] about 7%
  NA,          # [122] blank
  "10%",       # [123] about 10%
  "30%",       # [124] roughly 30%
  "15%",       # [125] approximately 15%
  "33%",       # [126] about a third = 33%
  "20%",       # [127] more than 20%
  NA,          # [128] blank
  NA,          # [129] blank
  "10%",       # [130] ~10%
  "10%",       # [131] 10%
  NA,          # [132] blank
  "32.5%",     # [133] about 30% to a third = 32.5%
  "44%",       # [134] about 44%
  "15%",       # [135] about 15%
  NA,          # [136] blank
  "40%",       # [137] 40%
  "5%",        # [138] about 5%
  "50%",       # [139] up to 50%
  "7%",        # [140] up to about 7%
  "12%",       # [141] approximately 12%
  NA,          # [142] blank
  NA,          # [143] blank
  "2%",        # [144] fewer than 1,000 roles (<2%)
  "10%",       # [145] under ~10%
  "27.5%",     # [146] roughly 25% to 30% = 27.5%
  "33%",       # [147] ~33%
  NA,          # [148] blank
  "13%",       # [149] ~13%
  "10%",       # [150] about 10%
  "10%",       # [151] more than 10%
  "15%",       # [152] under 15%
  "7%",        # [153] 7%
  "7%",        # [154] nearly 7%
  "8%",        # [155] roughly 8%
  "15%",       # [156] ~15%
  "10%",       # [157] about 10%
  NA,          # [158] blank
  "18%",       # [159] about 18%
  "75%",       # [160] 75%
  "15%",       # [161] about 15%
  "30%",       # [162] about 30%
  "6%",        # [163] about 6%
  NA,          # [164] blank
  NA,          # [165] blank
  NA,          # [166] blank
  "10%",       # [167] ~10%
  "20%",       # [168] about 20%
  "6%",        # [169] about 6%
  NA,          # [170] blank
  NA,          # [171] blank
  NA,          # [172] low single digits = NA
  "10%",       # [173] over 10%
  "4%",        # [174] ~4%
  "15%",       # [175] about 15%
  "45%",       # [176] 45%
  NA,          # [177] blank
  NA,          # [178] blank
  NA,          # [179] blank
  "50%",       # [180] about half = 50%
  "15%",       # [181] about 15%
  NA,          # [182] blank
  "8%",        # [183] ~8%
  NA,          # [184] blank
  NA,          # [185] blank
  "1.4%",      # [186] ~1.4%
  "5%",        # [187] under 5%
  "30%",       # [188] ~30%
  NA,          # [189] blank
  NA,          # [190] blank
  NA,          # [191] blank
  "23%",       # [192] about 23%
  "33%",       # [193] about a third = 33%
  "3%",        # [194] about 3%
  "2%",        # [195] ~2%
  NA,          # [196] blank
  NA,          # [197] blank
  "6.4%",      # [198] about 6.4%
  "6%",        # [199] about 6%
  NA,          # [200] blank
  "4%",        # [201] <4%
  "10%",       # [202] about 10%
  "40%",       # [203] just over 40%
  "10.5%",     # [204] ~6% and ~15% = take mid = 10.5%
  NA,          # [205] blank
  "3%",        # [206] ~3%
  "22%",       # [207] 22%
  "5%",        # [208] ~5%
  NA,          # [209] blank
  "4%",        # [210] about 4%
  "83%",       # [211] 10 of 12 technical writers = 83%
  NA,          # [212] blank
  "2.5%",      # [213] about 2 to 2.5%
  NA,          # [214] low single digits = NA
  "9%",        # [215] 9%
  NA,          # [216] blank
  NA,          # [217] blank
  "10%",       # [218] 10%
  "33%",       # [219] about a third = 33%
  "34%",       # [220] about 34%
  "8.5%",      # [221] 8.5%
  "7%",        # [222] 7%
  "60%",       # [223] about 60%
  "25%",       # [224] about 25%
  "10%",       # [225] about 10%
  "22%",       # [226] 22%
  NA,          # [227] blank
  "4%",        # [228] about 4%
  "21%",       # [229] approximately 21%
  "13%",       # [230] 13%
  "15%",       # [231] about 15%
  "20%",       # [232] 20%
  "10%",       # [233] about 10%
  NA,          # [234] blank
  "7%",        # [235] about 7%
  NA,          # [236] blank
  "10%",       # [237] 10%
  "20%",       # [238] about 20%
  "23%",       # [239] approximately 23%
  "9%",        # [240] ~9%
  "1%",        # [241] less than 1% affected = 1%
  NA,          # [242] blank
  "13%",       # [243] 13%
  "5%",        # [244] about 5%
  "20%",       # [245] about 20%
  "5%",        # [246] under 5%
  "7%",        # [247] ~7%
  "17%",       # [248] 17%
  NA,          # [249] blank
  "57%",       # [250] about 57%
  NA,          # [251] blank
  NA,          # [252] blank
  "4%",        # [253] about 4%
  NA,          # [254] "of 55,000 total cuts" - no base = NA
  "30%",       # [255] ~30%
  "16%",       # [256] about 16%
  "45%"        # [257] about 45%
)



layoffs$Jobfamily1 <- as.integer(
  grepl("Corporate functions", layoffs$Job.families, ignore.case = TRUE))
  
layoffs$Jobfamily2 <- as.integer(
  grepl("Software engineering and IT", layoffs$Job.families, ignore.case = TRUE))

layoffs$Jobfamily3 <- as.integer(
  grepl("Management layers", layoffs$Job.families, ignore.case = TRUE))

layoffs$Jobfamily4 <- as.integer(
  grepl("Operations and back office", layoffs$Job.families, ignore.case = TRUE))

layoffs$Jobfamily5 <- as.integer(
  grepl("Sales and marketing", layoffs$Job.families, ignore.case = TRUE))

layoffs$Jobfamily6 <- as.integer(
  grepl("Product and design", layoffs$Job.families, ignore.case = TRUE))

layoffs$Jobfamily7 <- as.integer(
  grepl("Writing, editorial and translation", layoffs$Job.families, ignore.case = TRUE))

layoffs$Jobfamily8 <- as.integer(
  grepl("Consulting and professional services", layoffs$Job.families, ignore.case = TRUE))

layoffs$Jobfamily9 <- as.integer(
  grepl("Content moderation", layoffs$Job.families, ignore.case = TRUE))

layoffs$Jobfamily10 <- as.integer(
  grepl("Customer service and support", layoffs$Job.families, ignore.case = TRUE))

layoffs$Jobfamily11 <- as.integer(
  grepl("Frontline and manual work", layoffs$Job.families, ignore.case = TRUE))

flag_cols <- paste0("Jobfamily", 1:11)

labels <- c("Corporate functions",
            "Software engineering and IT",
            "Management layers",
            "Operations and back office",
            "Sales and marketing",
            "Product and design",
            "Writing, editorial and translation",
            "Consulting and professional services",
            "Content moderation",
            "Customer service and support",
            "Frontline and manual work")

flag_cols <- paste0("Jobfamily", 1:11)
counts <- colSums(layoffs[, flag_cols] == 1, na.rm = TRUE)
names(counts) <- labels
counts <- sort(counts)

print(counts)

hist(layoffs$Roles.counted2,
     xlab = "# of roles laid off",
     main = "Frequency of Total Roles Laid Off")

par(mar = c(5, 16, 4, 4))
bp <- barplot(counts, horiz = TRUE, las = 1,
              xlim = c(0, max(counts) * 1.15),
              xlab = "Number of events flagged (1s)",
              main = "Layoff Events by Job Function")
layoffs1 %>% count(Roles.counted2)
layoffs %>% count(X..of.workforce2)

table(layoffs$Country)
country_tab <- sort(table(layoffs$Country), decreasing = TRUE)
print(country_tab)

clean_country <- trimws(sub("\\s*\\(.*$", "", layoffs$Country))

is_multi <- grepl(",|/|\\band\\b", clean_country) | grepl("^Global", clean_country)
clean_country[is_multi] <- "Global"

layoffs$Country <- clean_country

layoffs$Country <- factor(layoffs$Country)

country_tab <- sort(table(layoffs$Country), decreasing = TRUE)
print(country_tab)

barplot(country_tab, horiz = TRUE, las = 1,
        xlim = c(0, max(country_tab) * 1.15),
        xlab = "Number of events flagged (1s)",
        main = "Layoff Events by Country", 
        col = "lightblue")


layoffs <- layoffs %>%
  mutate(percentage_laid_off = as.numeric(as.character(X..of.workforce2)))

layoffs$workforce_pct <- as.numeric(sub("%", "", layoffs$X..of.workforce2))

workforce_by_country <- layoffs %>%
  group_by(Country) %>%
  summarise(
    n = n(),
    n_valid = sum(!is.na(workforce_pct)),
    mean_pct = mean(workforce_pct, na.rm = TRUE),
    median_pct = median(workforce_pct, na.rm = TRUE),
    sd_pct = sd(workforce_pct, na.rm = TRUE),
    min_pct = min(workforce_pct, na.rm = TRUE),
    max_pct = max(workforce_pct, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(n_valid > 0) %>%  
  arrange(desc(mean_pct))

labels <- c(workforce_by_country$Country[1], 
            rep("", nrow(workforce_by_country) - 2),
            workforce_by_country$Country[nrow(workforce_by_country)])

print(workforce_by_country)

barplot(
  workforce_by_country$mean_pct, 
  names.arg = workforce_by_country$Country,
  las = 1,
  main = "Average Workforce % Cut by Country",
  ylab = "Mean % of Workforce",
  col = "steelblue",
  cex.names = 0.8)

boxplot_data <- list()
boxplot_names <- character(11)

for (i in 1:11) {
  col_name <- paste0("Jobfamily", i)
  subset_data <- layoffs$workforce_pct[layoffs[[col_name]] == 1]
  boxplot_data[[i]] <- subset_data[!is.na(subset_data)]
  boxplot_names[i] <- paste0("JF", i)
}

summary(boxplot_data)
boxplot(boxplot_data, 
        names = boxplot_names,
        main = "Distribution of Workforce % Cut by Job Family",
        ylab = "% of Workforce Cut",
        xlab = "Job Family",
        las = 2,
        col = "steelblue",
        pch = 16,
        cex = 0.6)

layoffs$Country <- relevel(factor(layoffs$Country), ref = "United States")

layoff_function <- lmer(log(Roles.counted2) ~ Jobfamily1 + Jobfamily2 + Jobfamily3 + Jobfamily4 +
                        Jobfamily5 + Jobfamily6 + Jobfamily7 + Jobfamily8 + Jobfamily9 +
                        Jobfamily10 + Jobfamily11 + (1|Company) + Country,
                      data = layoffs)
summary(layoff_function)

plot(fitted(layoff_function),resid(layoff_function))

qqnorm(residuals(layoff_function), main = "Q-Q Plot of Residuals")
qqline(residuals(layoff_function))

plot(layoff_function, sqrt(abs(resid(.))) ~ fitted(.), 
     main = "Scale-Location Plot")

tapply(layoffs$Roles.counted2, layoffs$Jobfamily7, median)

library(car)
Anova(layoff_function, type = "II")
Confint(layoff_function)

layoff_function2 <- lmer(log(Roles.counted2) ~ Country + (1|Company), data = layoffs)
summary(layoff_function2)

qqnorm(residuals(layoff_function2), main = "Q-Q Plot of Residuals")
qqline(residuals(layoff_function2))
plot(layoff_function2)

anova(layoff_function, layoff_function2)

layoffs$X..of.workforce3 <- as.numeric(sub("%", "", layoffs$X..of.workforce2))

layoff_function3 <- glmer.nb(Roles.counted2 ~ Jobfamily1 + Jobfamily2 + Jobfamily3 + Jobfamily4 +
                           Jobfamily5 + Jobfamily6 + Jobfamily7 + Jobfamily8 + Jobfamily9 +
                           Jobfamily10 + Jobfamily11 + (1|Company) + Country,
                         data = layoffs)
summary(layoff_function3)
qqnorm(residuals(layoff_function3), main = "Q-Q Plot of Residuals")
qqline(residuals(layoff_function3))
plot(layoff_function3)
anova(layoff_function, layoff_function3)

layoff_function4 <- lmer(log(Roles.counted) ~ Jobfamily1 + Jobfamily2 + Jobfamily3 + Jobfamily4 +
                           Jobfamily5 + Jobfamily6 + Jobfamily7 + Jobfamily8 + Jobfamily9 +
                           Jobfamily10 + Jobfamily11 + (1|Company),
                         data = layoffs)
plot(layoff_function4)

qqnorm(residuals(layoff_function4), main = "Q-Q Plot of Residuals")
qqline(residuals(layoff_function4))
anova(layoff_function, layoff_function4)



write.csv(layoffs, file = "~/Documents/Fall 2026/MA678/layoffs.csv", row.names = FALSE)







