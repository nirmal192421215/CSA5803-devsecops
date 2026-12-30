cat("Experiment 11: Security Testing Best-Practice Evaluation\n\n")

target <- 7.5
bp_df <- data.frame(
  Practice = c("Threat_Mod", "SAST_CI", "SCA_Deps", "DAST_QA", "Pen_Test", "Bug_Bounty"),
  Team_A = c(8.0, 9.0, 8.5, 7.5, 7.0, 6.5),
  Team_B = c(7.0, 8.5, 8.0, 7.0, 6.5, 5.5),
  Team_C = c(5.5, 7.5, 6.5, 6.0, 5.0, 4.5),
  Team_D = c(6.5, 8.0, 7.5, 6.5, 6.0, 5.0)
)

teams <- c("Team_A", "Team_B", "Team_C", "Team_D")
bp_df$Avg <- round(rowMeans(bp_df[, teams]), 2)
bp_df$Status <- ifelse(bp_df$Avg >= target, "Pass", "Improve")
print(bp_df)

team_avg <- round(colMeans(bp_df[, teams]), 2)
cat("\nAverage Score by Team:\n")
print(team_avg)

kw <- kruskal.test(stack(bp_df[, teams])$values ~ stack(bp_df[, teams])$ind)
cat(sprintf("\nOverall Practice Avg: %.2f / 10 | Target: %.1f\n", mean(bp_df$Avg), target))
cat("Weakest Practice:", bp_df$Practice[which.min(bp_df$Avg)], "\n")
cat(sprintf("Kruskal-Wallis (Teams): H = %.2f, p-value = %.4f\n", kw$statistic, kw$p.value))

old_par <- par(no.readonly = TRUE)
par(mfrow = c(1, 2), mar = c(4.5, 6.2, 3, 1.2))

ord <- bp_df[order(bp_df$Avg), ]
cols <- ifelse(ord$Avg >= target, "seagreen", "darkorange")
barplot(ord$Avg, names.arg = ord$Practice, horiz = TRUE, las = 1,
        col = cols, xlim = c(0, 10), main = "Best-Practice Scores", xlab = "Score (0-10)")
abline(v = target, col = "navy", lty = 2, lwd = 2)

par(mar = c(4.5, 4.2, 3, 1.2))
t_cols <- ifelse(team_avg >= target, "seagreen", "tomato")
bp <- barplot(team_avg, col = t_cols, ylim = c(0, 10),
              main = "Average Score by Team", ylab = "Score (0-10)", cex.names = 0.85)
abline(h = target, col = "navy", lty = 2, lwd = 2)
text(bp, team_avg - 0.8, labels = team_avg, col = "white", font = 2, cex = 0.8)

par(old_par)
