library(baselinenowcast)

rt <- matrix(c(1, 1, 0, 10,
               0, 0, 8, NA,
               0, 10, NA, NA,
               0, NA, NA, NA), nrow = 4, byrow = TRUE)
delay_pmf <- estimate_delay(as_reporting_triangle(rt))

pt_nowcast_mat<- apply_delay(as_reporting_triangle(rt), delay_pmf)