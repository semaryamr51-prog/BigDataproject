hotel <- read.csv("data/H2_cleaned.csv")

alpha <- 0.05


# Lead Time vs Cancellation

means <- aggregate(LeadTime ~ IsCanceled,
                   hotel, mean)

print(means)

test1 <- t.test(LeadTime ~ IsCanceled,
                data = hotel)

print(test1)

mean_diff <- means$LeadTime[means$IsCanceled == 1] -
  means$LeadTime[means$IsCanceled == 0]

print(mean_diff)

if (test1$p.value < alpha) {
  print("Reject H0")
} else {
  print("Fail to reject H0")
}

# Deposit Type vs Cancellation

tab <- table(hotel$DepositType, hotel$IsCanceled)

print(tab)

print(prop.table(tab, margin = 1))

test2 <- chisq.test(tab)

print(test2$expected)

if (any(test2$expected < 5)) {
  set.seed(42)
  test2 <- chisq.test(tab,
                      simulate.p.value = TRUE,
                      B = 10000)
}

print(test2)

cramers_v <- sqrt(as.numeric(test2$statistic) /
                    (sum(tab) * min(nrow(tab)-1, ncol(tab)-1)))

print(cramers_v)

results <- data.frame(
  Test = c("Welch lead time", "Chi-square deposit type"),
  P = c(test1$p.value, test2$p.value)
)

results$AdjustedP <- p.adjust(results$P, method = "holm")

results$Decision <- ifelse(results$AdjustedP < alpha,
                           "Reject H0", "Fail to reject H0")

write.csv(results,
          "results/hypothesis_results.csv",
          row.names = FALSE)

capture.output(test1, test2, means, mean_diff, cramers_v,
               file = "results/hypothesis_details.txt")