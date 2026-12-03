# reproduce.R: one script that reproduces every number and figure of report v1.0.
# Fixture: fictional project for treehouse tests. No real data, papers or people.
# Run from report/:  Rscript reproduce.R   (about 20 seconds)
for (cmd in c("sim.R kill", "sim.R rest", "summarise.R", "figdata/fig2-accuracy.R"))
  stopifnot(system(paste("Rscript", cmd)) == 0)
