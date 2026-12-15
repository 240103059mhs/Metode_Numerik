f <- function(x) {
  x^3 - x - 2
}

secant <- function(f, x0, x1, tol = 1e-6, max_iter = 100) {
  hasil <- data.frame(
    iterasi = integer(),
    x_n_1 = numeric(),
    x_n = numeric(),
    x_next = numeric(),
    f_x = numeric(),
    error = numeric()
  )
  for (i in 1:max_iter) {
    fx0 <- f(x0)
    fx1 <- f(x1)
    if (abs(fx1 - fx0) < 1e-12) {
      stop("Pembagi terlalu dekat dengan nol.")
    }
    x_next <- x1 - fx1 * (x1 - x0) / (fx1 - fx0)
    error <- abs(x_next - x1)
    hasil <- rbind(hasil, data.frame(iterasi = i, x_n_1 = x0, x_n = x1, x_next = x_next, f_x = f(x_next), error = error))
    if (error < tol) {
      break
    }
    x0 <- x1
    x1 <- x_next
  }
  list(akar = x_next, iterasi = i, tabel = hasil)
}

hasil_secant <- secant(f = f, x0 = 1, x1 = 2, tol = 1e-6)
hasil_secant$akar
hasil_secant$tabel