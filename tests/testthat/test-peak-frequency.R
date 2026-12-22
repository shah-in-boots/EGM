# File: tests/testthat/test-peak-frequency.R
#
# Peak frequency has no open reference implementation to check against, so the
# validation tests use synthetic deflections of known sharpness and check the
# properties the patent's definition implies, not Abbott's values.

# Helpers ----

#' A biphasic deflection of known width
#'
#' The first derivative of a Gaussian, the textbook shape of a bipolar
#' electrogram. `sigma` sets how sharp it is, and so its peak frequency, and it
#' crosses zero at `centre`, which is where the annotation belongs. The
#' peak-to-peak amplitude is about 1.2 at `amplitude = 1`.
simulate_deflection <- function(
  sigma = 0.002,
  frequency = 2000,
  width = 0.2,
  centre = width / 2,
  amplitude = 1
) {
  t <- seq(0, width, by = 1 / frequency)
  amplitude * -(t - centre) * exp(-(t - centre)^2 / (2 * sigma^2)) / sigma
}

#' A window of interest from an electrophysiology study, in mV
#'
#' Two bipolar channels of different sharpness beside a surface lead, starting
#' at sample `first_sample` of a notional source record. `units` labels the
#' channels' header, to build a window the amplitude gate cannot read.
simulate_window <- function(first_sample = 0L, frequency = 2000, units = "mV") {
  sharp <- simulate_deflection(sigma = 0.001, frequency = frequency)
  blunt <- simulate_deflection(sigma = 0.004, frequency = frequency)
  n <- length(sharp)

  EGM(
    signal_table(
      sample = as.integer(first_sample + seq_len(n) - 1L),
      I = blunt,
      `ABL D` = sharp,
      `CS 1-2` = blunt,
      units = "physical"
    ),
    header_table(
      label = c("I", "ABL D", "CS 1-2"),
      frequency = frequency,
      samples = n,
      ADC_units = units
    )
  )
}

# Measurement ----

test_that("VALIDATION a sharper deflection has a higher peak frequency, annotated where it crosses zero", {
  sigma <- c(0.001, 0.002, 0.005)
  results <- lapply(sigma, function(s) {
    calculate_peak_frequency(simulate_deflection(sigma = s), frequency = 2000)
  })
  pf <- vapply(results, `[[`, numeric(1), "peak_frequency")

  # The measure is one of sharpness: halving the width doubles it
  expect_equal(pf * sigma, rep(0.445, 3), tolerance = 0.02)

  # 401 samples centred on the zero crossing, the steepest point of the wave
  expect_equal(vapply(results, `[[`, integer(1), "index"), rep(201L, 3))
})

test_that("VALIDATION the annotation falls on the sharpest deflection, not the most energetic", {
  # Equal amplitudes 100 ms apart; the blunt one carries the most energy
  x <- simulate_deflection(sigma = 0.001, centre = 0.05) +
    simulate_deflection(sigma = 0.004, centre = 0.15)

  expect_equal(calculate_peak_frequency(x, frequency = 2000)$index, 101L)
})

test_that("VALIDATION peak frequency ignores amplitude and baseline but not what else is in the window", {
  x <- simulate_deflection()
  pf <- calculate_peak_frequency(x, frequency = 2000)$peak_frequency

  # The energy is normalised to its own maximum, so scale cancels
  expect_equal(calculate_peak_frequency(10 * x, frequency = 2000)$peak_frequency, pf)

  # An offset and a linear drift are removed before the transform
  drift <- 5 + seq(-0.5, 0.5, length.out = length(x))
  expect_equal(calculate_peak_frequency(x + drift, frequency = 2000)$peak_frequency, pf)

  # A far-field hump of the same size takes over the normaliser, which is why
  # the window and the high-pass filter matter
  t <- seq(0, 0.2, by = 1 / 2000)
  far_field <- exp(-(t - 0.06)^2 / (2 * 0.015^2))
  expect_lt(calculate_peak_frequency(x + far_field, frequency = 2000)$peak_frequency, pf / 2)
})

test_that("VALIDATION the scale grid tops out at the 716 Hz ceiling reported at 2 kHz", {
  expect_equal(
    calculate_peak_frequency(simulate_deflection(), frequency = 2000)$frequency_ceiling,
    716.2,
    tolerance = 1e-4
  )

  # Below its ceiling a 1 kHz recording reads the same as a 2 kHz one
  expect_equal(
    calculate_peak_frequency(simulate_deflection(frequency = 1000), frequency = 1000)$peak_frequency,
    calculate_peak_frequency(simulate_deflection(frequency = 2000), frequency = 2000)$peak_frequency
  )

  # An impulse is sharper than any scale, so it saturates, and a saturated
  # value has to compare equal to the ceiling for the check to be usable
  impulse <- calculate_peak_frequency(c(numeric(200), 1, numeric(200)), frequency = 1000)
  expect_identical(impulse$peak_frequency, impulse$frequency_ceiling)
})

test_that("a window below the peak-to-peak gate is returned as NA rather than measured", {
  gated <- calculate_peak_frequency(simulate_deflection(amplitude = 0.02), frequency = 2000)
  expect_true(is.na(gated$peak_frequency))
  expect_true(is.na(gated$index))

  # 0.06 mV peak to peak passes, though each peak alone is under 0.04
  expect_false(is.na(
    calculate_peak_frequency(simulate_deflection(amplitude = 0.05), frequency = 2000)$peak_frequency
  ))

  # With the gate off, a flat window has no energy to measure
  expect_true(is.na(calculate_peak_frequency(rep(1, 100), frequency = 2000, min_amplitude = 0)$peak_frequency))

  expect_error(calculate_peak_frequency(simulate_deflection(), 2000, threshold = 0), "between 0 and 1")
})

# Electrograms ----

test_that("extract_peak_frequency measures each intracardiac channel of every window", {
  beats <- new_windows(list(simulate_window(0L), simulate_window(5000L)))
  pf <- extract_peak_frequency(beats)

  # The surface lead is left out without being asked
  expect_equal(pf$window, c(1L, 1L, 2L, 2L))
  expect_equal(pf$channel, rep(c("ABL D", "CS 1-2"), 2))
  expect_gt(pf$peak_frequency[1], pf$peak_frequency[2])

  # Annotation times are read from each window's own sample column
  expect_equal(pf$sample, c(200L, 200L, 5200L, 5200L))

  # A surface lead is measured when named, and a record of nothing else refused
  expect_equal(extract_peak_frequency(beats, channels = "I")$channel, c("I", "I"))
  surface_only <- read_wfdb("ecg", test_path(), units = "physical")
  expect_error(extract_peak_frequency(surface_only), "surface ECG lead")
})

test_that("extract_peak_frequency refuses to gate a window it cannot read in mV", {
  digital <- read_wfdb("egm", test_path())
  expect_error(extract_peak_frequency(digital), "digital ADC counts")
  expect_equal(nrow(extract_peak_frequency(digital, min_amplitude = 0)), 11)

  # Every window is checked, not only the first
  expect_error(
    extract_peak_frequency(list(simulate_window(), simulate_window(units = "uV"))),
    "window 2 holds values in uV"
  )

  # The same record in physical units measures every intracardiac channel
  physical <- read_wfdb("egm", test_path(), units = "physical")
  pf <- extract_peak_frequency(physical)
  expect_false(any(c("I", "III", "V1") %in% pf$channel))
  expect_equal(nrow(pf), 11)
})
