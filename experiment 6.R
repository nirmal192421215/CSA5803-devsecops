cat("Experiment 6: SAST Vulnerability Analysis\n\n")

sast <- data.frame(
  Module = c("Auth", "Payment", "Orders", "Search", "Admin"),
  Critical = c(2, 1, 0, 1, 3),
  High = c(4, 3, 2, 3, 5),
  Medium = c(6, 5, 4, 6, 7),
  Low = c(5, 4, 5, 6, 4),
  True_Pos = c(14, 11, 9, 12, 16),
  False_Pos = c(3, 2, 2, 4, 3)
)

sast$Total <- sast$Critical + sast$High + sast$Medium + sast$Low
sast$Precision <- round(sast$True_Pos / sast$Total * 100, 1)
print(sast)

tot_tp <- sum(sast$True_Pos)
tot_fp <- sum(sast$False_Pos)
cat(sprintf("\nTotal Findings: %d | True Positives: %d | False Positives: %d\n",
            tot_tp + tot_fp, tot_tp, tot_fp))
cat(sprintf("Overall SAST Precision: %.1f%%\n", tot_tp / (tot_tp + tot_fp) * 100))

sev_mat <- t(as.matrix(sast[, c("Low", "Medium", "High", "Critical")]))
colnames(sev_mat) <- sast$Module
cat("\nTotals by Severity:\n")
print(rowSums(sev_mat))

old_par <- par(no.readonly = TRUE)
par(mfrow = c(1, 2), mar = c(4.5, 4.2, 3, 1.2))

barplot(sev_mat, col = c("palegreen", "gold", "orange", "firebrick"),
        ylim = c(0, 24), main = "SAST Findings by Module",
        ylab = "Findings", cex.names = 0.85)
legend("topleft", legend = rownames(sev_mat), horiz = TRUE, cex = 0.65,
       fill = c("palegreen", "gold", "orange", "firebrick"), bty = "n")

tp_fp <- rbind(True_Pos = sast$True_Pos, False_Pos = sast$False_Pos)
colnames(tp_fp) <- sast$Module
barplot(tp_fp, beside = TRUE, col = c("seagreen", "tomato"),
        ylim = c(0, 20), main = "True vs False Positives",
        ylab = "Count", cex.names = 0.85)
legend("topleft", legend = c("True Pos", "False Pos"),
       fill = c("seagreen", "tomato"), bty = "n", cex = 0.78)

par(old_par)
