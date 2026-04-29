
rm(list = ls())
if (!require("WRS2")) install.packages("WRS2")
library(WRS2)


data("diet", package = "WRS2")
df <- as.data.frame(diet)


df$pre.weight <- as.numeric(unlist(df[[3]]))
df$weight6weeks <- as.numeric(unlist(df[[4]]))
df$Diet <- as.factor(unlist(df[[2]]))
df$gender <- as.factor(unlist(df[[1]]))

df <- df[!is.na(df$pre.weight) & !is.na(df$weight6weeks), ]
df$weight_loss <- df$pre.weight - df$weight6weeks


summary_stats <- aggregate(weight_loss ~ Diet, data = df, function(x) c(
  Середнє = round(mean(x), 2),
  Мін = round(min(x), 2),
  Макс = round(max(x), 2),
  Кількість = length(x)
))


summary_stats <- do.call(data.frame, summary_stats)
colnames(summary_stats) <- c("Тип_дієти", "Сер_втрата_кг", "Мін_кг", "Макс_кг", "К-сть_людей")

cat("\n======================================================\n")
cat("       ПІДСУМКОВА ТАБЛИЦЯ ЕФЕКТИВНОСТІ ДІЄТ           \n")
cat("======================================================\n")
print(summary_stats)
cat("======================================================\n")


anova_res <- aov(weight_loss ~ Diet, data = df)
cat("\n--- Результати аналізу ANOVA (Чи є різниця між дієтами?) ---\n")
print(summary(anova_res))

# 5. ПОКРАЩЕНА ВІЗУАЛІЗАЦІЯ (Українською)
# Налаштування кольорів та шрифтів
par(mar=c(5, 5, 4, 2), family = "sans")

boxplot(weight_loss ~ Diet, data = df, 
        col = c("#FF9999", "#99FF99", "#9999FF"), 
        border = "#333333",
        main = "Порівняння ефективності дієт",
        xlab = "Номер дієти (1, 2 або 3)", 
        ylab = "Втрачена вага за 6 тижнів (кг)",
        notch = TRUE,  
        las = 1)

abline(h = 0, col = "red", lty = 2)
grid(nx = NA, ny = NULL, col = "lightgray", lty = "dotted")

cat("\nПОРАДА: Подивіться на таблицю вище. Дієта з найбільшим 'Сер_втрата_кг'\n")
cat("є найбільш ефективною за результатами експерименту.\n")
