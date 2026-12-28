cat("Experiment 3: Shift-Left vs Traditional Security\n\n")

phases <- c("Req", "Design", "Coding", "Testing", "Prod")
df <- data.frame(
  Phase = phases,
  Traditional = c(4, 7, 15, 29, 45),
  Shift_Left = c(24, 28, 30, 13, 5),
  Cost_USD = c(150, 450, 900, 2800, 9500)
)

df$Trad_Cost <- df$Traditional * df$Cost_USD
df$Shift_Cost <- df$Shift_Left * df$Cost_USD
print(df)

trad_cost <- sum(df$Trad_Cost)
shift_cost <- sum(df$Shift_Cost)
savings_pct <- round((trad_cost - shift_cost) / trad_cost * 100, 1)

trad_early <- sum(df$Traditional[1:3])
shift_early <- sum(df$Shift_Left[1:3])
pt <- prop.test(c(shift_early, trad_early), c(sum(df$Shift_Left), sum(df$Traditional)))

cat(sprintf("\nTraditional Cost: USD %d | Shift-Left Cost: USD %d\n", trad_cost, shift_cost))
cat(sprintf("Cost Savings: %.1f%% | Early Detection: %d%% vs %d%%\n", savings_pct, trad_early, shift_early))
cat(sprintf("Proportion Test: X2 = %.2f, p-value = %.3e\n", pt$statistic, pt$p.value))

old_par <- par(no.readonly = TRUE)
par(mfrow = c(1, 2), mar = c(4.5, 4.5, 3, 1.2))

def_mat <- rbind(Traditional = df$Traditional, Shift_Left = df$Shift_Left)
colnames(def_mat) <- phases
barplot(def_mat, beside = TRUE, col = c("tomato", "dodgerblue"),
        ylim = c(0, 52), main = "Defects by SDLC Phase", ylab = "Defects", cex.names = 0.78)
legend("topleft", legend = c("Traditional", "Shift-Left"),
       fill = c("tomato", "dodgerblue"), bty = "n", cex = 0.8)

cost_mat <- rbind(Traditional = df$Trad_Cost / 1000, Shift_Left = df$Shift_Cost / 1000)
colnames(cost_mat) <- phases
barplot(cost_mat, beside = TRUE, col = c("tomato", "dodgerblue"),
        ylim = c(0, 480), main = "Total Cost by Phase", ylab = "Cost (Thousand USD)", cex.names = 0.78)
legend("topleft", legend = c("Traditional", "Shift-Left"),
       fill = c("tomato", "dodgerblue"), bty = "n", cex = 0.8)

par(old_par)
