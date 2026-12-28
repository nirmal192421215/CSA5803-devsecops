cat("Experiment 1: DevOps vs Secure DevOps Data Analysis\n\n")

months <- c("Jan", "Feb", "Mar", "Apr", "May", "Jun")

data <- data.frame(
  Month = rep(months, 2),
  Approach = rep(c("DevOps", "Secure_DevOps"), each = 6),
  Lead_Time = c(34, 32, 36, 31, 33, 30, 24, 22, 20, 18, 16, 14),
  Prod_Vulns = c(20, 22, 19, 24, 21, 23, 10, 8, 7, 5, 4, 3),
  MTTR = c(16.5, 18.0, 15.5, 19.0, 17.5, 16.0, 8.5, 7.2, 6.4, 5.1, 4.3, 3.6),
  Failure_Pct = c(18, 20, 17, 21, 19, 18, 11, 9, 8, 7, 6, 5)
)

print(data)

means <- aggregate(cbind(Lead_Time, Prod_Vulns, MTTR, Failure_Pct) ~ Approach, data, mean)
cat("\nMean Metrics by Approach:\n")
print(means)

dev <- data[data$Approach == "DevOps", ]
sec <- data[data$Approach == "Secure_DevOps", ]

vuln_red <- round((mean(dev$Prod_Vulns) - mean(sec$Prod_Vulns)) / mean(dev$Prod_Vulns) * 100, 1)
mttr_red <- round((mean(dev$MTTR) - mean(sec$MTTR)) / mean(dev$MTTR) * 100, 1)
cat(sprintf("\nVulnerability Reduction: %.1f%% | MTTR Reduction: %.1f%%\n", vuln_red, mttr_red))

tt <- t.test(dev$Prod_Vulns, sec$Prod_Vulns)
cat(sprintf("t-Test (Prod Vulns): t = %.2f, p-value = %.4f\n", tt$statistic, tt$p.value))

old_par <- par(no.readonly = TRUE)
par(mfrow = c(1, 2), mar = c(4.5, 4.2, 3, 1.2))

mat <- as.matrix(means[, -1])
rownames(mat) <- means$Approach
barplot(mat, beside = TRUE, col = c("tomato", "seagreen"),
        ylim = c(0, 42), main = "Mean KPI Comparison", ylab = "Value", cex.names = 0.78)
legend("topright", legend = rownames(mat), fill = c("tomato", "seagreen"), bty = "n", cex = 0.8)

plot(1:6, dev$Prod_Vulns, type = "o", pch = 16, col = "tomato", lwd = 2,
     ylim = c(0, 28), xaxt = "n", xlab = "Month", ylab = "Vulnerabilities",
     main = "Monthly Prod Vulnerabilities")
lines(1:6, sec$Prod_Vulns, type = "o", pch = 17, col = "seagreen", lwd = 2)
axis(1, at = 1:6, labels = months)
legend("topright", legend = c("DevOps", "Secure_DevOps"),
       col = c("tomato", "seagreen"), pch = c(16, 17), lwd = 2, bty = "n", cex = 0.8)

par(old_par)
