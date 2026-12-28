cat("Experiment 2: Secure by Design Analysis\n\n")

modules <- data.frame(
  Module = c("Auth_API", "Payment", "Orders", "Profile", "Search", "Notify", "Reports", "Upload"),
  Pattern = c("Secure", "Secure", "Secure", "Standard", "Standard", "Standard", "Legacy", "Legacy"),
  Least_Priv = c(9, 10, 8, 7, 6, 6, 4, 3),
  Input_Val = c(9, 9, 8, 7, 7, 6, 5, 3),
  Encryption = c(10, 10, 9, 8, 7, 7, 5, 4),
  Threat_Model = c(9, 9, 8, 6, 5, 5, 3, 2),
  Critical_Flaws = c(0, 0, 1, 2, 2, 3, 5, 7)
)

pillars <- c("Least_Priv", "Input_Val", "Encryption", "Threat_Model")
modules$Security_Index <- round(rowMeans(modules[, pillars]) * 10, 1)
print(modules)

cat("\nAverage by Design Pattern:\n")
print(aggregate(cbind(Security_Index, Critical_Flaws) ~ Pattern, modules, mean))

cor_res <- cor.test(modules$Security_Index, modules$Critical_Flaws)
fit <- lm(Critical_Flaws ~ Security_Index, data = modules)
cat(sprintf("\nCorrelation: r = %.3f, p-value = %.4f\n", cor_res$estimate, cor_res$p.value))
cat("Weakest Pillar:", names(which.min(colMeans(modules[, pillars]))), "\n")

old_par <- par(no.readonly = TRUE)
par(mfrow = c(1, 2), mar = c(4.5, 5.5, 3, 1.2))

ord <- modules[order(modules$Security_Index), ]
cols <- ifelse(ord$Pattern == "Secure", "seagreen", ifelse(ord$Pattern == "Standard", "gold", "tomato"))
barplot(ord$Security_Index, names.arg = ord$Module, horiz = TRUE, las = 1,
        col = cols, xlim = c(0, 105), main = "Security Index by Module", xlab = "Score (0-100)")
abline(v = 80, col = "navy", lty = 2)

par(mar = c(4.5, 4.2, 3, 1.2))
plot(modules$Security_Index, modules$Critical_Flaws, pch = 19, col = "navy",
     xlim = c(25, 100), ylim = c(-0.5, 8),
     xlab = "Security Index", ylab = "Critical Flaws", main = "Index vs Critical Flaws")
abline(fit, col = "tomato", lwd = 2, lty = 2)
legend("topright", legend = sprintf("r = %.2f", cor_res$estimate), bty = "n", cex = 0.85)

par(old_par)
