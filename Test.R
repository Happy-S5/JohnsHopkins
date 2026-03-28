library(dplyr)
library(purrr)

#----------------------------
# Inputs
#----------------------------
groups <- tibble::tibble(
  group  = c("A", "B", "C", "D"),
  n      = c(120, 80, 60, 40),
  base   = c(65000, 78000, 90000, 105000),
  w_cola = c(1.25, 1.10, 0.95, 0.85)   # bigger -> less COLA (inverse weighting)
)

total_budget <- 1.8e6

min_cola_per_emp <- 300
max_cola_per_emp <- 8000

#----------------------------
# Score function (edit if needed)
#----------------------------
score_alloc <- function(df) {
  cola_pct <- df$cola_per_emp / df$base
  var(cola_pct)  # smaller = better
  as.numeric(as.character(sprintf("%.3e\n", cola_pct)))  #Test#
}

#----------------------------
# One Monte Carlo draw (PER-EMP inverse weighting; feasible)
#----------------------------
one_draw <- function(groups, total_budget,
                     min_cola_per_emp = -Inf, max_cola_per_emp = Inf) {
  
  G <- nrow(groups)
  
  inv_w <- 1 / groups$w_cola
  
  # randomize around inverse weights
  mult <- runif(G, min = 0.7, max = 1.3)
  raw_per_emp <- inv_w * mult
  
  # scale so sum(n * cola_per_emp) == total_budget
  k <- total_budget / sum(raw_per_emp * groups$n)
  cola_per_emp <- raw_per_emp * k
  
  # reject if violates bounds
  if (any(cola_per_emp < min_cola_per_emp) || any(cola_per_emp > max_cola_per_emp)) {
    return(NULL)
  }
  
  out <- groups %>%
    mutate(
      cola_per_emp = cola_per_emp,
      cola_group   = cola_per_emp * n,
      #share        = cola_group / sum(cola_group),
      new_base     = base + cola_per_emp
    )
  
  out$score <- score_alloc(out)
  out
}

#----------------------------
# Run simulation with lapply
#----------------------------
set.seed(123)
B <- 20000

sims <- lapply(seq_len(B), \(i) one_draw(groups, total_budget,
                                         min_cola_per_emp, max_cola_per_emp))
sims <- Filter(Negate(is.null), sims)

length(sims)  # should be > 0 now

#----------------------------
# Pick best (min score)
#----------------------------
stopifnot(length(sims) > 0)

scores <- vapply(sims, \(x) x$score[1], numeric(1))
best <- sims[[ which.min(scores) ]]

best

