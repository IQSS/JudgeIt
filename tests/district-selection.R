library(JudgeIt)

election <- data.frame(
    vote = c(.42, .48, .39, .56, .55, .51, .61, .52, .57, .60),
    x = 1:10, turnout = 100 * (1:10)
)
fit <- judgeit(vote ~ x, vote.formula = turnout ~ 1, data = election,
               weight = "turnout")
fit$lambda <- 0.5

all.districts <- JudgeIt:::judgeit.preprocess(fit, year = 1)
pair <- JudgeIt:::judgeit.preprocess(fit, year = 1, district.select = 9:10)
stopifnot(identical(pair$gamma.std, all.districts$gamma.std[9:10]))

one <- JudgeIt:::judgeit.preprocess(fit, year = 1, district.select = 9)
stopifnot(identical(one$mult, all.districts$mult[9, , drop = FALSE]))
