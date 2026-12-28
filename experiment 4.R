cat("Experiment 4: Early Vulnerability Detection Analysis\n\n")

stages <- c("IDE", "SAST", "DAST", "PenTest", "Prod")
vulns <- data.frame(
  ID = paste0("V", 1:15),
  Stage = factor(rep(stages, each = 3), levels = stages),
  Severity = factor(c("Low", "Medium", "High", "Low", "Medium", "High",
                      "Medium", "High", "Critical", "Medium", "High", "Critical",
                      "High", "Critical", "Critical"),
                    levels = c("Low", "Medium", "High", "Critical")),
  Age_Days = c(1, 2, 2, 4, 5, 6, 12, 14, 16, 22, 26, 29, 44, 52, 65),
  Fix_Cost = c(120, 180, 260, 420, 620, 880, 1200, 1900, 2600,
               2900, 4100, 5400, 8900, 13500, 17800)
)

print(vulns)

tbl <- table(vulns$Severity, vulns$Stage)
cat("\nSeverity vs Stage Count:\n")
print(tbl)

cat("\nAverage Age (Days) and Fix Cost by Stage:\n")
print(aggregate(cbind(Age_Days, Fix_Cost) ~ Stage, vulns, mean))

early_pct <- round(sum(vulns$Stage %in% c("IDE", "SAST")) / nrow(vulns) * 100, 1)
cr <- cor.test(vulns$Age_Days, vulns$Fix_Cost)
cat(sprintf("\nEarly Detection Rate (IDE + SAST): %.1f%%\n", early_pct))
cat(sprintf("Correlation (Age vs Cost): r = %.3f, p-value = %.3e\n", cr$estimate, cr$p.value))

old_par <- par(no.readonly = TRUE)
par(mfrow = c(1, 2), mar = c(4.5, 4.5, 3, 1.2))

barplot(tbl, col = c("palegreen", "gold", "orange", "firebrick"),
        ylim = c(0, 4.5), main = "Vulnerabilities by Stage", ylab = "Count", cex.names = 0.78)
legend("top", legend = rownames(tbl), horiz = TRUE, cex = 0.65,
       fill = c("palegreen", "gold", "orange", "firebrick"), bty = "n")

plot(vulns$Age_Days, vulns$Fix_Cost / 1000, pch = 19, col = "steelblue",
     xlab = "Detection Age (Days)", ylab = "Fix Cost (Thousand USD)",
     main = "Detection Age vs Fix Cost")
abline(lm(I(Fix_Cost / 1000) ~ Age_Days, data = vulns), col = "tomato", lwd = 2, lty = 2)
legend("topleft", legend = sprintf("r = %.2f", cr$estimate), bty = "n", cex = 0.85)

par(old_par)
