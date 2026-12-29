################################################################
#       1. Цел на изследването: настройки, данни, променливи
################################################################

PACKAGES = c("nortest", "lmtest", "DescTools", "ggplot2", "gplots", "corrplot")

for (package in PACKAGES) {
    suppressPackageStartupMessages(library(package, character.only = TRUE))
}

DATA_FILE   = "Data/Data_000.csv"
FIGURES     = "Figures"
RESULTS     = c(csv = "Results/Results_001", json = "Results/Results_002")

ALPHA       = 0.05
DPI         = 150
WIDTH       = 10
BLUE        = rgb(0.27, 0.51, 0.71, 0.3)

dir.create(FIGURES, showWarnings = FALSE)
for (folder in RESULTS) dir.create(folder, showWarnings = FALSE, recursive = TRUE)

SAVE_PLOT <- function(name, height, layout, expr) {
    png(file.path(FIGURES, paste0(name, ".png")),
        width = WIDTH, height = height, units = "in", res = DPI)
    par(mfrow = layout)
    par(mar = c(4, 4, 2, 1), cex = 0.8)
    expr
    invisible(dev.off())
}

SAVE_TABLE <- function(table, name) {
    write.csv(table, file.path(RESULTS["csv"], paste0(name, ".csv")))
}

SAVE_VALUES <- function(values, name) {
    items <- paste0("    \"", names(values), "\": ", sapply(values, function(v) {
        if (is.character(v)) paste0("\"", v, "\"") else format(v, digits = 10)
    }))

    writeLines(c("{", paste(items, collapse = ",\n"), "}"),
               file.path(RESULTS["json"], paste0(name, ".json")))
}

SEED = 2024

set.seed(SEED)

loans <- read.csv(DATA_FILE)

cleaning <- list(rows       = nrow(loans),
                 columns    = ncol(loans),
                 missing    = sum(is.na(loans)),
                 duplicated = sum(duplicated(loans)))

print(unlist(cleaning))
SAVE_VALUES(cleaning, "Results_001")

loans$rate    <- 100 * loans$int.rate
loans$purpose <- factor(loans$purpose)
loans$paid    <- factor(loans$not.fully.paid,
                        levels = c(0, 1), labels = c("Yes", "No"))

TARGET      = "rate"
NUMERIC     = c("fico", "revol.util", "dti")
CONTINUOUS  = c(TARGET, NUMERIC)
CATEGORICAL = "purpose"



################################################################
#       2. Едномерен анализ
################################################################

center <- t(sapply(loans[CONTINUOUS], function(x) {
    c(Mean   = mean(x),     Median = median(x),
      Mode   = Mode(x)[1],  Min    = min(x),
      Q1     = unname(quantile(x, 0.25)),
      Q3     = unname(quantile(x, 0.75)),
      Max    = max(x))
}))

variation <- t(sapply(loans[CONTINUOUS], function(x) {
    c(Range  = max(x) - min(x),     Var = var(x),
      SD     = sd(x),               IQR = IQR(x),
      MAD    = mad(x))
}))

print(round(center, 3)); print(round(variation, 3))

SAVE_TABLE(center,    "Results_001")
SAVE_TABLE(variation, "Results_002")

SAVE_PLOT("Images_001", 7.6, c(3, 4), {
    for (v in CONTINUOUS) {
        x <- loans[[v]]

        plot(density(x), lwd = 2, col = "blue", main = v,
             xlab = "", ylab = "Плътност")
        abline(v = mean(x) + c(-3, 0, 3) * sd(x), lwd = 2,
               col = c("black", "red", "black"))
    }

    for (v in CONTINUOUS) {
        hist(loans[[v]], breaks = 30, col = "steelblue", border = "white",
             main = "", xlab = "", ylab = "Честота")
    }

    for (v in CONTINUOUS) {
        boxplot(loans[[v]], horizontal = TRUE, col = "palevioletred",
                xlab = v)
    }
})

normality <- t(sapply(loans[CONTINUOUS], function(x) {
    test <- ad.test(x)

    c(AD = unname(test$statistic), p.value = test$p.value)
}))

print(normality)
SAVE_TABLE(normality, "Results_003")

categories <- data.frame(Count = as.vector(table(loans$purpose)),
                         Share = as.vector(prop.table(table(loans$purpose))),
                         row.names = levels(loans$purpose))

print(categories)
SAVE_TABLE(categories, "Results_004")

SAVE_PLOT("Images_002", 3.4, c(1, 1), {
    par(mar = c(4, 10, 1, 1))
    barplot(sort(prop.table(table(loans$purpose))), horiz = TRUE, las = 1,
            col = "steelblue", border = "white", xlim = c(0, 0.45),
            xlab = "Дял от кредитите")
})

GROUPS <- function(f) {
    result <- sapply(loans[CONTINUOUS], function(x) tapply(x, loans$purpose, f))
    data.frame(Count = as.vector(table(loans$purpose)), result)
}

groups.mean   <- GROUPS(mean)
groups.median <- GROUPS(median)
groups.sd     <- GROUPS(sd)
groups.mad    <- GROUPS(mad)

print(groups.mean); print(groups.median); print(groups.sd); print(groups.mad)

SAVE_TABLE(groups.mean,   "Results_005")
SAVE_TABLE(groups.median, "Results_006")
SAVE_TABLE(groups.sd,     "Results_007")
SAVE_TABLE(groups.mad,    "Results_008")



################################################################
#       3. Многомерен анализ
################################################################

SAVE_PLOT("Images_003", 4.6, c(1, 2), {
    par(mar = c(9, 4, 2, 1))
    boxplot(rate ~ purpose, data = loans, las = 2, xlab = "",
            ylab = "rate (%)", col = "lightblue", main = "Boxplot")
    suppressWarnings(
        plotmeans(rate ~ purpose, data = loans, las = 2, xlab = "",
                  ylab = "rate (%)", n.label = FALSE, barcol = "red", gap = 0,
                  main = "Средни с доверителни интервали"))
})

violin <- ggplot(loans, aes(x = purpose, y = rate, fill = purpose)) +
    geom_violin(trim = FALSE) + coord_flip() +
    stat_summary(fun = mean, geom = "point", color = "black") +
    labs(x = "", y = "rate (%)") +
    theme_grey(base_size = 10) + theme(legend.position = "none")

ggsave(file.path(FIGURES, "Images_004.png"), violin,
       width = WIDTH, height = 3.6, dpi = DPI)

correlations <- t(sapply(NUMERIC, function(v) {
    c(Pearson  = cor(loans[[v]], loans$rate, method = "pearson"),
      Spearman = cor(loans[[v]], loans$rate, method = "spearman"),
      Kendall  = cor(loans[[v]], loans$rate, method = "kendall"))
}))

print(round(correlations, 4))
SAVE_TABLE(correlations, "Results_009")

SAVE_PLOT("Images_005", 3.8, c(1, 3), {
    for (v in NUMERIC) {
        plot(loans[[v]], loans$rate, pch = 20, cex = 0.4, col = BLUE,
             xlab = v, ylab = "rate (%)", main = paste("rate ~", v))
        abline(lm(loans$rate ~ loans[[v]]), col = "forestgreen",
               lwd = 2, lty = 4)
        legend("topright", bty = "n", cex = 0.85, legend = c(
            paste("Pearson:",  round(correlations[v, "Pearson"],  2)),
            paste("Spearman:", round(correlations[v, "Spearman"], 2)),
            paste("Kendall:",  round(correlations[v, "Kendall"],  2))))
    }
})

cor.matrix <- cor(loans[CONTINUOUS])

print(round(cor.matrix, 3))
SAVE_TABLE(cor.matrix, "Results_010")

SAVE_PLOT("Images_006", 4.2, c(1, 1), {
    corrplot(corr = cor.matrix, method = "circle", addCoef.col = "black",
             tl.col = "black", mar = c(0, 0, 0, 0))
})



################################################################
#       4. Проверка на хипотези
################################################################

MU = 12

checks <- c(sapply(split(loans$rate, loans$paid),
                   function(x) ad.test(x)$p.value),
            sapply(split(loans$rate, loans$purpose),
                   function(x) ad.test(x)$p.value))

print(checks)
SAVE_VALUES(list(rate = ad.test(loans$rate)$p.value,
                 max  = max(checks)), "Results_002")

H1 <- wilcox.test(x = loans$rate, alternative = "two.sided", mu = MU)
H2 <- wilcox.test(rate ~ paid, data = loans, alternative = "two.sided")
H3 <- kruskal.test(rate ~ purpose, data = loans)

print(H1); print(H2); print(H3)

Z1 = sign(median(loans$rate) - MU) * qnorm(H1$p.value / 2, lower.tail = FALSE)
Z2 = -qnorm(H2$p.value / 2, lower.tail = FALSE)

hypotheses <- data.frame(
    Test      = c("Wilcoxon", "Wilcoxon", "Kruskal-Wallis"),
    Statistic = c(H1$statistic, H2$statistic, H3$statistic),
    p.value   = c(H1$p.value, H2$p.value, H3$p.value),
    row.names = c("H1", "H2", "H3"))

print(hypotheses)
SAVE_TABLE(hypotheses, "Results_011")

paid.groups <- data.frame(Count  = as.vector(table(loans$paid)),
                          Mean   = as.vector(tapply(loans$rate, loans$paid, mean)),
                          Median = as.vector(tapply(loans$rate, loans$paid, median)),
                          row.names = levels(loans$paid))

print(paid.groups)
SAVE_TABLE(paid.groups, "Results_012")

SAVE_VALUES(list(mu        = MU,
                 mean      = mean(loans$rate),
                 median    = median(loans$rate),
                 z1        = Z1,
                 z2        = Z2,
                 z.crit    = qnorm(1 - ALPHA / 2),
                 chi.df    = unname(H3$parameter),
                 chi.value = unname(H3$statistic),
                 chi.crit  = qchisq(1 - ALPHA, H3$parameter)), "Results_003")

pairs <- pairwise.wilcox.test(loans$rate, loans$purpose,
                              p.adjust.method = "holm")

print(pairs)
SAVE_TABLE(pairs$p.value, "Results_013")

SAVE_VALUES(list(count    = sum(!is.na(pairs$p.value)),
                 rejected = sum(pairs$p.value < ALPHA, na.rm = TRUE)), "Results_004")



################################################################
#       5. Линейни модели и избор на най-добрия
################################################################

M1 <- lm(rate ~ fico,       data = loans)
M2 <- lm(rate ~ revol.util, data = loans)
M3 <- lm(rate ~ dti,        data = loans)

MODELS <- list(M1 = M1, M2 = M2, M3 = M3)

for (name in names(MODELS)) {
    print(name)
    print(summary(MODELS[[name]]))
}

estimates <- data.frame(
    Variable  = sapply(MODELS, function(m) names(coef(m))[2]),
    Intercept = sapply(MODELS, function(m) coef(m)[[1]]),
    Slope     = sapply(MODELS, function(m) coef(m)[[2]]),
    Std.Error = sapply(MODELS, function(m) summary(m)$coefficients[2, 2]),
    t         = sapply(MODELS, function(m) summary(m)$coefficients[2, 3]),
    p.value   = sapply(MODELS, function(m) summary(m)$coefficients[2, 4]),
    Lower     = sapply(MODELS, function(m) confint(m, level = 1 - ALPHA)[2, 1]),
    Upper     = sapply(MODELS, function(m) confint(m, level = 1 - ALPHA)[2, 2]))

print(estimates)
SAVE_TABLE(estimates, "Results_014")

comparison <- data.frame(
    Variable  = estimates$Variable,
    R2        = sapply(MODELS, function(m) summary(m)$r.squared),
    R2.adj    = sapply(MODELS, function(m) summary(m)$adj.r.squared),
    Sigma     = sapply(MODELS, function(m) summary(m)$sigma),
    MAE       = sapply(MODELS, function(m) mean(abs(residuals(m)))),
    p.value   = estimates$p.value)

SIGNIFICANT         <- comparison$p.value < ALPHA
BEST_NAME           <- names(MODELS)[SIGNIFICANT][which.max(comparison$R2.adj[SIGNIFICANT])]
BEST                <- MODELS[[BEST_NAME]]
comparison$Selected <- names(MODELS) == BEST_NAME

print(comparison)
SAVE_TABLE(comparison, "Results_015")

loans$predicted <- fitted(BEST)
loans$error     <- residuals(BEST)

ERRORS <- function(group) {
    data.frame(Count = as.vector(table(group)),
               Rate  = as.vector(tapply(loans$rate, group, mean)),
               Bias  = as.vector(tapply(loans$error, group, mean)),
               MAE   = as.vector(tapply(abs(loans$error), group, mean)),
               row.names = levels(group))
}

loans$fico.group <- cut(loans$fico, breaks = c(600, 660, 700, 740, 780, 830),
                        labels = c("612-657", "662-697", "702-737",
                                   "742-777", "782-827"))

errors.fico     <- ERRORS(loans$fico.group)
errors.purpose  <- ERRORS(loans$purpose)

print(errors.fico); print(errors.purpose)

SAVE_TABLE(errors.fico,    "Results_016")
SAVE_TABLE(errors.purpose, "Results_017")

SHOWN   = c("fico", "revol.util", "dti", "purpose", "rate", "predicted")
largest <- loans[order(-abs(loans$error))[1:8], c(SHOWN, "error")]

print(largest)
SAVE_TABLE(largest, "Results_018")

SAVE_PLOT("Images_007", 3.8, c(1, 2), {
    plot(loans$predicted, loans$rate, pch = 20, cex = 0.4, col = BLUE,
         xlab = "Модел (%)", ylab = "Реална лихва (%)",
         main = "Реална лихва и стойност от модела")
    abline(a = 0, b = 1, col = "red", lwd = 2)

    hist(loans$error, breaks = 40, col = "steelblue", border = "white",
         xlab = "Грешка (процентни пункта)", ylab = "Честота",
         main = "Разпределение на грешките")
})

SAVE_VALUES(list(best   = BEST_NAME,
                 rmse   = sqrt(mean(loans$error^2)),
                 mae    = mean(abs(loans$error)),
                 within = mean(abs(loans$error) <= 1)), "Results_005")

FICO_VALUES = c(650, 700, 750, 800)

new        <- data.frame(fico = FICO_VALUES)
confidence <- predict(BEST, new, interval = "confidence", level = 1 - ALPHA)
prediction <- predict(BEST, new, interval = "prediction", level = 1 - ALPHA)

predictions <- data.frame(Fit        = confidence[, "fit"],
                          Conf.Lower = confidence[, "lwr"],
                          Conf.Upper = confidence[, "upr"],
                          Pred.Lower = prediction[, "lwr"],
                          Pred.Upper = prediction[, "upr"],
                          row.names  = FICO_VALUES)

print(predictions)
SAVE_TABLE(predictions, "Results_019")

own <- predict(BEST, loans, interval = "prediction", level = 1 - ALPHA)

SAVE_VALUES(list(coverage = mean(loans$rate >= own[, "lwr"] &
                                 loans$rate <= own[, "upr"])), "Results_006")

index  <- sample(nrow(loans), nrow(loans) %/% 2)
first  <- loans[index, ]
second <- loans[-index, ]

HALF         <- lm(formula(BEST), data = first)
first.error  <- residuals(HALF)
second.error <- second$rate - predict(HALF, second)

R2 <- function(error, real) {
    1 - sum(error^2) / sum((real - mean(real))^2)
}

halves <- data.frame(
    Count     = c(nrow(loans), nrow(first), nrow(second)),
    Intercept = c(coef(BEST)[[1]], coef(HALF)[[1]], NA),
    Slope     = c(coef(BEST)[[2]], coef(HALF)[[2]], NA),
    MAE       = c(mean(abs(loans$error)), mean(abs(first.error)),
                  mean(abs(second.error))),
    RMSE      = c(sqrt(mean(loans$error^2)), sqrt(mean(first.error^2)),
                  sqrt(mean(second.error^2))),
    R2        = c(R2(loans$error, loans$rate), R2(first.error, first$rate),
                  R2(second.error, second$rate)),
    row.names = c("all", "first", "second"))

print(halves)
SAVE_TABLE(halves, "Results_020")



################################################################
#       6. Диагностика на моделите
################################################################

diagnostics <- t(sapply(MODELS, function(m) {
    ad <- ad.test(residuals(m))
    bp <- bptest(m)
    dw <- dwtest(m)

    c(AD   = unname(ad$statistic), AD.p = ad$p.value,
      BP   = unname(bp$statistic), BP.p = unname(bp$p.value),
      DW   = unname(dw$statistic), DW.p = dw$p.value)
}))

print(round(diagnostics, 4))
SAVE_TABLE(diagnostics, "Results_021")

shuffled <- loans[sample(nrow(loans)), ]

order.check <- t(sapply(MODELS, function(m) {
    file   <- dwtest(m)
    random <- dwtest(formula(m), data = shuffled)

    c(DW.file   = unname(file$statistic),   p.file   = file$p.value,
      DW.random = unname(random$statistic), p.random = random$p.value)
}))

print(round(order.check, 4))
SAVE_TABLE(order.check, "Results_022")

K = qnorm(1 - ALPHA / 2)

SAVE_PLOT("Images_008", 9, c(3, 3), {
    for (name in names(MODELS)) {
        m <- MODELS[[name]]

        plot(fitted(m), residuals(m), pch = 20, cex = 0.4, col = BLUE,
             xlab = "Прогноза", ylab = "Остатък",
             main = paste(name, "- остатъци"))
        abline(h = 0, col = "forestgreen", lwd = 2)
        abline(h = K * c(-1, 1) * sd(residuals(m)),
               col = "red", lwd = 2, lty = 4)

        hist(residuals(m), breaks = 40, col = "steelblue", border = "white",
             xlab = "Остатък", ylab = "Честота",
             main = paste(name, "- хистограма"))

        qqnorm(residuals(m), pch = 20, cex = 0.4, col = BLUE,
               xlab = "Теоретични квантили", ylab = "Квантили на остатъците",
               main = paste(name, "- квантили"))
        qqline(residuals(m), col = "red", lwd = 2)
    }
})

fico.mean <- tapply(loans$rate, loans$fico, mean)

SAVE_PLOT("Images_009", 3.8, c(1, 2), {
    plot(as.numeric(names(fico.mean)), fico.mean, pch = 20, col = "steelblue",
         xlab = "fico", ylab = "Средна лихва (%)",
         main = "Средна лихва за всяка стойност на fico")
    abline(M1, col = "red", lwd = 2)

    barplot(errors.fico$Bias, names.arg = rownames(errors.fico),
            col = "steelblue", border = "white", cex.names = 0.8,
            xlab = "fico", ylab = "Средна грешка (пункта)",
            main = "Отместване по интервали на fico")
    abline(h = 0)
})

SAVE_VALUES(list(values = length(fico.mean)), "Results_007")



################################################################
#       7. Извод и заключение
################################################################

LEVELS  = c("low", "middle", "high")
flows   <- table(Real      = cut(loans$rate, c(-Inf, 10, 14, Inf),
                                 labels = LEVELS, right = FALSE),
                 Predicted = cut(loans$predicted, c(-Inf, 10, 14, Inf),
                                 labels = LEVELS, right = FALSE))

print(flows)
SAVE_TABLE(as.data.frame(flows), "Results_023")
