cat("Experiment 10: OWASP Vulnerability Analysis\n\n")

owasp <- data.frame(
  Code = c("A01", "A02", "A03", "A04", "A05", "A06", "A07", "A08", "A09", "A10"),
  Detected = c(28, 12, 24, 15, 22, 30, 16, 11, 18, 9),
  Exploitable = c(14, 3, 11, 5, 7, 13, 6, 3, 4, 2),
  Avg_CVSS = c(8.6, 5.9, 8.9, 6.8, 6.4, 8.2, 7.1, 6.2, 5.4, 6.0)
)

owasp$Exploit_Pct <- round(owasp$Exploitable / owasp$Detected * 100, 1)
owasp$Level <- ifelse(owasp$Avg_CVSS >= 8, "Critical",
                      ifelse(owasp$Avg_CVSS >= 6.5, "High", "Medium"))
print(owasp)

cr <- cor.test(owasp$Avg_CVSS, owasp$Exploit_Pct)
cat(sprintf("\nTotal Detected: %d | Total Exploitable: %d (%.1f%%)\n",
            sum(owasp$Detected), sum(owasp$Exploitable),
            sum(owasp$Exploitable) / sum(owasp$Detected) * 100))
cat(sprintf("Correlation (CVSS vs Exploit %%): r = %.3f, p-value = %.4f\n",
            cr$estimate, cr$p.value))

top3 <- owasp[order(-owasp$Exploitable), ][1:3, c("Code", "Exploitable", "Avg_CVSS")]
cat("\nTop 3 Most Exploitable Categories:\n")
print(top3, row.names = FALSE)

old_par <- par(no.readonly = TRUE)
par(mfrow = c(1, 2), mar = c(4.8, 4.2, 3, 1.2))

mat <- rbind(Detected = owasp$Detected, Exploitable = owasp$Exploitable)
colnames(mat) <- owasp$Code
barplot(mat, beside = TRUE, col = c("steelblue", "firebrick"),
        ylim = c(0, 36), main = "Detected vs Exploitable",
        ylab = "Count", cex.names = 0.74, las = 2)
legend("topright", legend = c("Detected", "Exploitable"),
       fill = c("steelblue", "firebrick"), bty = "n", cex = 0.78)

plot(owasp$Avg_CVSS, owasp$Exploit_Pct, pch = 19, col = "firebrick",
     xlim = c(5, 9.4), ylim = c(15, 58),
     xlab = "Average CVSS Score", ylab = "Exploit Rate (%)",
     main = "CVSS vs Exploit Rate")
abline(lm(Exploit_Pct ~ Avg_CVSS, data = owasp), col = "navy", lwd = 2, lty = 2)
y_off <- ifelse(owasp$Code == "A10", -2.8, 2.6)
text(owasp$Avg_CVSS, owasp$Exploit_Pct + y_off, labels = owasp$Code, cex = 0.68)
legend("topleft", legend = sprintf("r = %.2f", cr$estimate), bty = "n", cex = 0.85)

par(old_par)
