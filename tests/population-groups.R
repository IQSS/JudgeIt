library(JudgeIt)

election <- data.frame(vote = c(.42, .48, .39, .56, .55, .51, .61, .52),
                       x = 1:8, young = 10 * (1:8), older = 100 - 10 * (1:8))
fit <- function(data, groups) {
    model <- judgeit(vote ~ x, vote.formula = I(young + older) ~ 1,
                     data = data, pop.groups = groups)
    model$lambda <- 0.4
    model
}

single <- fit(election, ~ young + older)
series <- fit(list(election), ~ young + older)
expected <- as.matrix(election[c("young", "older")])
rownames(expected) <- rownames(election)
for (model in list(single, series)) {
    stopifnot(identical(model$pop.groups[[1]], expected))
    power <- voting.power(model, year = 1)
    stopifnot(identical(colnames(power$output), c("young", "older")))
}

one <- fit(election, ~ 0 + young)
stopifnot(identical(colnames(voting.power(one, year = 1)$output), "young"))

# A replacement map needs its own populations, or the usual turnout fallback.
larger <- rbind(single$covars[[1]], c(1, 9))
mapped <- suppressWarnings(JudgeIt:::judgeit.preprocess(
    single, year = 1, predict = TRUE, new.covariate.matrix = larger))
stopifnot(identical(mapped$pop.mat, mapped$turnoutvec))

saved <- single
saved$pop.groups <- list(NA)
legacy <- JudgeIt:::judgeit.preprocess(saved, year = 1)
stopifnot(identical(legacy$pop.mat, legacy$turnoutvec))

election$vote[2] <- 0.01
removed <- judgeit(vote ~ x, vote.formula = I(young + older) ~ 1,
                   data = election, pop.groups = ~ young + older,
                   uncontesteds.method = "remove")
stopifnot(identical(removed$pop.groups[[1]], expected[-2, , drop = FALSE]))

replacement <- rbind(expected, c(90, 10))
mapped <- suppressWarnings(JudgeIt:::judgeit.preprocess(
    single, year = 1, predict = TRUE, new.covariate.matrix = larger,
    new.pop.groups = replacement))
stopifnot(identical(mapped$pop.mat, replacement))
