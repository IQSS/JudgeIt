library(JudgeIt)

election <- data.frame(vote = c(.42, .48, .39, .56, .55, .51, .61, .52),
                       x = 1:8)
fit <- judgeit(vote ~ x, data = election)
fit$lambda <- 0.4
for (predict in c(FALSE, TRUE)) {
    out <- JudgeIt:::judgeit.preprocess(fit, year = 1, predict = predict)
    X <- fit$covars[[1]]
    lambda <- if (predict) 0 else fit$lambda
    Q <- (1 - lambda) * X
    variance <- diag(Q %*% fit$vc[[1]] %*% t(Q)) +
        (1 - lambda^2) * fit$sigma^2
    stopifnot(isTRUE(all.equal(as.numeric(out$std), as.numeric(sqrt(variance)))))
}
