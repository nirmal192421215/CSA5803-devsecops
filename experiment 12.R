cat("Experiment 12: Fuzz Testing Analysis\n\n")

fuzz <- data.frame(
  Target = c("JSON_Par", "IMG_Dec", "TLS_Hand", "Auth_Tok", "SQL_Lex", "PDF_Read"),
  Exec_M = c(30, 38, 26, 22, 34, 45),
  Coverage_Pct = c(68, 84, 62, 55, 76, 91),
  Crashes = c(18, 27, 14, 10, 22, 31),
  Unique_Bugs = c(6, 9, 5, 3, 7, 11)
)

fuzz$Dedup_Pct <- round(fuzz$Unique_Bugs / fuzz$Crashes * 100, 1)
print(fuzz)

cr <- cor.test(fuzz$Coverage_Pct, fuzz$Unique_Bugs)
cat(sprintf("\nTotal Executions: %dM | Total Crashes: %d | Unique Bugs: %d\n",
            sum(fuzz$Exec_M), sum(fuzz$Crashes), sum(fuzz$Unique_Bugs)))
cat("Most Bug-Prone Target:", fuzz$Target[which.max(fuzz$Unique_Bugs)], "\n")
cat(sprintf("Correlation (Coverage vs Unique Bugs): r = %.3f, p-value = %.4f\n",
            cr$estimate, cr$p.value))

old_par <- par(no.readonly = TRUE)
par(mfrow = c(1, 2), mar = c(5.2, 4.2, 3, 1.2))

mat <- rbind(Crashes = fuzz$Crashes, Unique_Bugs = fuzz$Unique_Bugs)
colnames(mat) <- fuzz$Target
barplot(mat, beside = TRUE, col = c("tomato", "dodgerblue"),
        ylim = c(0, 38), main = "Crashes vs Unique Bugs",
        ylab = "Count", cex.names = 0.74, las = 2)
legend("topleft", legend = c("Total Crashes", "Unique Bugs"),
       fill = c("tomato", "dodgerblue"), bty = "n", cex = 0.78)

plot(fuzz$Coverage_Pct, fuzz$Unique_Bugs, pch = 19, col = "navy",
     xlim = c(52, 94), ylim = c(1, 13),
     xlab = "Code Coverage (%)", ylab = "Unique Bugs Found",
     main = "Coverage vs Unique Bugs")
abline(lm(Unique_Bugs ~ Coverage_Pct, data = fuzz), col = "tomato", lwd = 2, lty = 2)
text(fuzz$Coverage_Pct, fuzz$Unique_Bugs + 0.8, labels = fuzz$Target, cex = 0.65)
legend("topleft", legend = sprintf("r = %.2f", cr$estimate), bty = "n", cex = 0.82)

par(old_par)
