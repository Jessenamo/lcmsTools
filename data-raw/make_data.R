set.seed(123)

lcms_example <- data.frame(
  sample_id = paste0("S", 1:30),
  group = rep(c("Control", "Treatment"), each = 15),
  intensity = c(
    rlnorm(15, meanlog = 7.5, sdlog = 0.5),
    rlnorm(15, meanlog = 7.8, sdlog = 0.5)
  )
)

lcms_example$intensity <- round(lcms_example$intensity, 0)

usethis::use_data(lcms_example, overwrite = TRUE)

