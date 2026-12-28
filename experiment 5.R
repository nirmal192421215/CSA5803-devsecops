cat("Experiment 5: Secure Coding and OWASP Compliance Analysis\n\n")

sla <- 85
owasp <- data.frame(
  Code = c("A01", "A02", "A03", "A04", "A05", "A06", "A07", "A08", "A09", "A10"),
  Auth = c(82, 92, 89, 78, 85, 76, 90, 88, 79, 94),
  Payment = c(78, 95, 86, 84, 82, 74, 91, 86, 82, 92),
  Admin = c(68, 86, 74, 66, 70, 64, 79, 77, 65, 83),
  Violations = c(29, 12, 22, 22, 24, 31, 16, 15, 23, 10),
  Fixed = c(20, 11, 16, 14, 17, 19, 12, 13, 14, 9)
)

owasp$Avg_Pct <- round(rowMeans(owasp[, c("Auth", "Payment", "Admin")]), 1)
owasp$Status <- ifelse(owasp$Avg_Pct >= sla, "Compliant", "Non-Compliant")
owasp$Fix_Rate <- round(owasp$Fixed / owasp$Violations * 100, 1)
print(owasp)

cat(sprintf("\nOverall Compliance: %.1f%% | Compliant Categories: %d / 10\n",
            mean(owasp$Avg_Pct), sum(owasp$Status == "Compliant")))
cat(sprintf("Overall Remediation Rate: %.1f%%\n",
            sum(owasp$Fixed) / sum(owasp$Violations) * 100))

cat("\nAverage Compliance by Service:\n")
print(round(colMeans(owasp[, c("Auth", "Payment", "Admin")]), 1))

old_par <- par(no.readonly = TRUE)
par(mfrow = c(1, 2), mar = c(4.5, 4.2, 3, 1.2))

ord <- owasp[order(owasp$Avg_Pct), ]
cols <- ifelse(ord$Avg_Pct >= sla, "seagreen", "tomato")
barplot(ord$Avg_Pct, names.arg = ord$Code, horiz = TRUE, las = 1,
        col = cols, xlim = c(0, 105), main = "OWASP Compliance (%)", xlab = "Compliance (%)")
abline(v = sla, col = "navy", lty = 2, lwd = 2)

mat <- rbind(Violations = owasp$Violations, Fixed = owasp$Fixed)
colnames(mat) <- owasp$Code
barplot(mat, beside = TRUE, col = c("tomato", "seagreen"), ylim = c(0, 38),
        main = "Violations vs Fixed", ylab = "Count", cex.names = 0.75, las = 2)
legend("topright", legend = c("Violations", "Fixed"), fill = c("tomato", "seagreen"), bty = "n", cex = 0.8)

par(old_par)
