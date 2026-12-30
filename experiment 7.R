cat("Experiment 7: DevSecOps Vulnerability Analysis\n\n")

sprints <- c("S1", "S2", "S3", "S4", "S5", "S6")
ds <- data.frame(
  Sprint = sprints,
  Found = c(28, 25, 22, 19, 16, 13),
  Resolved = c(14, 17, 19, 18, 17, 15),
  Backlog = c(26, 34, 37, 38, 37, 35),
  MTTR_Days = c(12.5, 10.2, 8.6, 6.9, 5.4, 4.1),
  Scan_Mins = c(18, 16, 15, 13, 12, 10)
)

ds$Fix_Rate <- round(ds$Resolved / ds$Found * 100, 1)
print(ds)

drop_pct <- round((ds$Found[1] - ds$Found[6]) / ds$Found[1] * 100, 1)
mttr_drop <- round((ds$MTTR_Days[1] - ds$MTTR_Days[6]) / ds$MTTR_Days[1] * 100, 1)
cr <- cor.test(ds$Scan_Mins, ds$MTTR_Days)

cat(sprintf("\nVulnerability Drop (S1 to S6): %.1f%%\n", drop_pct))
cat(sprintf("MTTR Improvement (S1 to S6):   %.1f%%\n", mttr_drop))
cat(sprintf("Mean Fix Rate: %.1f%% | Correlation (Scan Time vs MTTR): r = %.3f\n",
            mean(ds$Fix_Rate), cr$estimate))

old_par <- par(no.readonly = TRUE)
par(mfrow = c(1, 2), mar = c(4.5, 4.2, 3, 1.2))

plot(1:6, ds$Found, type = "o", pch = 16, col = "tomato", lwd = 2,
     ylim = c(0, 34), xaxt = "n", xlab = "Sprint", ylab = "Count",
     main = "Found vs Resolved")
lines(1:6, ds$Resolved, type = "o", pch = 17, col = "seagreen", lwd = 2)
axis(1, at = 1:6, labels = sprints)
legend("topright", legend = c("Found", "Resolved"),
       col = c("tomato", "seagreen"), pch = c(16, 17), lwd = 2, bty = "n", cex = 0.8)

bp <- barplot(ds$MTTR_Days, names.arg = sprints, col = "steelblue",
              ylim = c(0, 15), main = "MTTR Trend Across Sprints",
              xlab = "Sprint", ylab = "MTTR (Days)")
text(bp, ds$MTTR_Days + 0.7, labels = ds$MTTR_Days, cex = 0.78)

par(old_par)
