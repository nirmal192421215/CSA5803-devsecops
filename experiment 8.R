cat("Experiment 8: Secure Coding Vulnerability Analysis\n\n")

sc <- data.frame(
  Flaw = c("SQLi", "XSS", "CSRF", "Hard_Pass", "Path_Trav", "Buf_Over"),
  Before = c(14, 18, 9, 11, 7, 6),
  After = c(3, 5, 2, 2, 1, 1)
)

sc$Reduced <- sc$Before - sc$After
sc$Drop_Pct <- round(sc$Reduced / sc$Before * 100, 1)
print(sc)

tot_before <- sum(sc$Before)
tot_after <- sum(sc$After)
tt <- t.test(sc$Before, sc$After, paired = TRUE)

cat(sprintf("\nTotal Before: %d | Total After: %d | Overall Drop: %.1f%%\n",
            tot_before, tot_after, (tot_before - tot_after) / tot_before * 100))
cat(sprintf("Paired t-Test: t = %.2f, p-value = %.4f\n", tt$statistic, tt$p.value))
cat("Top Flaw Before Training:", sc$Flaw[which.max(sc$Before)], "\n")

old_par <- par(no.readonly = TRUE)
par(mfrow = c(1, 2), mar = c(5.2, 4.2, 3, 1.2))

mat <- rbind(Before = sc$Before, After = sc$After)
colnames(mat) <- sc$Flaw
barplot(mat, beside = TRUE, col = c("tomato", "seagreen"),
        ylim = c(0, 22), main = "Flaws Before vs After",
        ylab = "Count", cex.names = 0.78, las = 2)
legend("topright", legend = c("Before", "After"),
       fill = c("tomato", "seagreen"), bty = "n", cex = 0.8)

par(mar = c(4.5, 5.5, 3, 1.2))
ord <- sc[order(sc$Drop_Pct), ]
bp <- barplot(ord$Drop_Pct, names.arg = ord$Flaw, horiz = TRUE, las = 1,
              col = "steelblue", xlim = c(0, 105),
              main = "Reduction After Training (%)", xlab = "Reduction (%)")
text(ord$Drop_Pct + 6, bp, labels = paste0(ord$Drop_Pct, "%"), cex = 0.72)

par(old_par)
