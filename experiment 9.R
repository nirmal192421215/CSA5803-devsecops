cat("Experiment 9: DAST Security Testing Analysis\n\n")

dast <- data.frame(
  Endpoint = c("login", "pay", "search", "profile", "upload", "admin"),
  High = c(3, 4, 2, 1, 3, 4),
  Medium = c(4, 3, 5, 3, 4, 5),
  Low = c(5, 4, 6, 4, 5, 3),
  Scan_Sec = c(45, 72, 60, 38, 66, 80)
)

dast$Alerts <- dast$High + dast$Medium + dast$Low
dast$Risk_Score <- dast$High * 10 + dast$Medium * 5 + dast$Low
print(dast)

cr <- cor.test(dast$Scan_Sec, dast$Alerts)
cat(sprintf("\nTotal Alerts: %d | Mean Scan Time: %.1f sec\n",
            sum(dast$Alerts), mean(dast$Scan_Sec)))
cat("Highest Risk Endpoint:", dast$Endpoint[which.max(dast$Risk_Score)],
    "(Score:", max(dast$Risk_Score), ")\n")
cat(sprintf("Correlation (Scan Time vs Alerts): r = %.3f, p-value = %.4f\n",
            cr$estimate, cr$p.value))

old_par <- par(no.readonly = TRUE)
par(mfrow = c(1, 2), mar = c(4.8, 4.2, 3, 1.2))

sev_mat <- t(as.matrix(dast[, c("Low", "Medium", "High")]))
colnames(sev_mat) <- dast$Endpoint
barplot(sev_mat, col = c("palegreen", "gold", "firebrick"),
        ylim = c(0, 17), main = "DAST Alerts by Endpoint",
        ylab = "Alerts", cex.names = 0.78, las = 2)
legend("top", legend = c("Low", "Medium", "High"), horiz = TRUE,
       fill = c("palegreen", "gold", "firebrick"), bty = "n", cex = 0.72)

par(mar = c(4.5, 5.2, 3, 1.2))
ord <- dast[order(dast$Risk_Score), ]
bp <- barplot(ord$Risk_Score, names.arg = ord$Endpoint, horiz = TRUE, las = 1,
              col = "darkorange", xlim = c(0, 82),
              main = "Endpoint Risk Score", xlab = "Weighted Risk Score")
text(ord$Risk_Score + 4, bp, labels = ord$Risk_Score, cex = 0.75)

par(old_par)
