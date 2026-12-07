# Set seed so the random order is reproducible
set.seed(375)

# 1. Create all 8 unique combinations of the 3 factors (High/Low)
# (Matches your proposal: Hook [1=High, 4=Low], Stop [5=High, 3=Low], Tension [1=High, 3=Low])
settings <- expand.grid(
  hook = c("Low", "High"),
  stop = c("Low", "High"),
  tension = c("Low", "High")
)

# 2. Replicate each setting combination 4 times (32 total runs)
design <- settings[rep(seq_len(nrow(settings)), each = 4), ]

# 3. Randomize the run order (Completely Randomized Design)
random_design <- design[sample(nrow(design)), ]

# 4. Add a clean run_order column and a blank distance column for data entry
random_design$run_order <- 1:nrow(random_design)
random_design$distance <- NA

# Reorder columns and reset row names
random_design <- random_design[, c("run_order", "hook", "stop", "tension", "distance")]
rownames(random_design) <- NULL

# View the randomized test schedule in the console
print(random_design)
