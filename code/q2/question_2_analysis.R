time.fit <- aggregate(load.cpr, list(quartile = players$quartile), mean)
print(pos.fit)
print(time.fit)
print(max(abs(pos.cpr - as.matrix(pos.fit[, -1])),
          abs(time.cpr - as.matrix(time.fit[, -1]))))
# For load 4 or 5 use one minus the cumulative probability through 3.
high.pos <- cbind(Observed = 1 - pos.cpr[, 3],
                  Fitted = 1 - pos.fit[, 4])
high.time <- cbind(Observed = 1 - time.cpr[, 3],
                   Fitted = 1 - time.fit[, 4])
print(high.pos)
print(high.time)
write.csv(high.pos, file.path(output.dir, "high_load_position.csv"))
write.csv(high.time, file.path(output.dir, "high_load_minutes.csv"))

# Figure 1: observed and fitted high-load proportions.
plot.calibration <- function() {
  old.par <- par(no.readonly = TRUE)
  on.exit(par(old.par))
  par(mfrow = c(1, 2), mar = c(3.6, 4.1, .65, .5), mgp = c(2.3, .65, 0), cex = .85)
  plot(1:4, high.pos[, 1], pch = 19, col = "#153C64",
       ylim = c(0, .6), xaxt = "n",
       xlab = "Position", ylab = "High-load proportion")
  axis(1, at = 1:4, labels = rownames(pos.cpr))
  points(1:4, high.pos[, 2], pch = 17, col = "#C06127")
  legend("topleft", c("Observed", "Fitted"),
         col = c("#153C64", "#C06127"), pch = c(19, 17),
         bty = "n", cex = .8)
  plot(1:4, high.time[, 1], pch = 19, col = "#153C64",
       ylim = c(0, .6), xaxt = "n",
       xlab = "Playing-time quartile", ylab = "High-load proportion")
  axis(1, at = 1:4, labels = rownames(time.cpr))
  points(1:4, high.time[, 2], pch = 17, col = "#C06127")
}

pdf(file.path(output.dir, "training_load_calibration.pdf"),
    width = 7.4, height = 2.10)
plot.calibration()
dev.off()
if (interactive()) plot.calibration()

cat("\n--- FITTED CATEGORY PROBABILITIES ---\n")
# Week 9: fitted category probabilities for illustrative player profiles.
new.players <- data.frame(position = c("DEF", "DEF"), minutes_k = c(0, 0),
                          team = c("Ashford United", "Longton City"))
new.pr <- predict(load.final, new.players, type = "probs")
print(cbind(new.players, round(new.pr, 3),
            High = round(rowSums(new.pr[, 4:5]), 3)))
print(sessionInfo())

cat("\nAnalysis complete. Files saved in:", output.dir, "\n")
if (interactive()) {
  cat("Use the back/forward arrows in the RStudio Plots pane to review both figures.\n")
}
