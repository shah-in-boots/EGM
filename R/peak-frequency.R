# Peak frequency ---------------------------------------------------------------

# Peak frequency is the highest frequency an electrogram carries with appreciable
# energy inside a window of interest, read off a continuous wavelet scalogram.
# It is the measure Abbott's EnSite X annotates as "PF". Abbott's own description
# (Payne et al.) was not available, so this file implements the definition in
# St. Jude Medical's patents on an open wavelet transform, and names every
# parameter the patents leave unstated.

#' Peak frequency of electrograms
#'
#' @description
#'
#' `r lifecycle::badge("experimental")`
#'
#' Measures the peak frequency of each intracardiac channel of an `EGM`, or of
#' every window in a `windows` collection, in the manner of the peak frequency
#' annotation of Abbott's EnSite X system. A sharp, near-field deflection
#' carries a high peak frequency and a blunt, far-field one a low peak
#' frequency, whatever their amplitudes. The measurement itself is described in
#' [calculate_peak_frequency()].
#'
#' @details Each `EGM`, and each window of a collection, is treated as one
#'   window of interest: a single peak frequency is returned for each channel,
#'   with the sample at which it occurs. So the window decides what is being
#'   measured. Cut windows of roughly 100 to 300 ms around the activation of
#'   interest (see [get_windows()] and [by_beat()]), with both boundaries on
#'   isoelectric baseline, since a longer window lets in far-field activity and
#'   a second deflection, and both move the result; Taguchi et al. saw the
#'   annotated component change with the window of interest on the EnSite
#'   system itself.
#'
#'   The measure is defined on bipolar and omnipolar electrograms, and not on
#'   unipolar ones. Surface ECG leads are therefore left out unless named in
#'   `channels`. Nothing in the signal says whether a channel is bipolar, so an
#'   intracardiac unipolar channel is measured like any other and returns a
#'   plausible number.
#'
#'   The amplitude gate is a voltage in mV, so a window read in digital ADC
#'   counts, or one whose header gives another unit, is refused while the gate
#'   is on. Read the record with `read_wfdb(..., units = "physical")`, or set
#'   `min_amplitude = 0`.
#'
#' @param object An `EGM`, measured as a single window, or a `windows`
#'   collection (or list of `EGM` objects), measured window by window.
#'
#' @param channels A `character` vector of the channel names to measure.
#'   Defaults to every channel of the first window that is not a surface ECG
#'   lead.
#'
#' @inheritParams calculate_peak_frequency
#'
#' @return A `data.table` with one row per window and channel:
#'
#'   - `window` - the position of the window in the collection, `1` for an
#'     `EGM`.
#'   - `channel` - the channel name.
#'   - `peak_frequency` - the peak frequency in Hz, `NA` where the window falls
#'     below `min_amplitude` or holds no wavelet energy.
#'   - `sample` - the sample at which it occurs, read from the window's own
#'     `sample` column. [get_windows()] renumbers each window from 0 unless it
#'     is cut with `adjust_sample_indices = FALSE`, which keeps the source
#'     record's numbering so the value can be placed as an annotation.
#'   - `frequency_ceiling` - the highest frequency the scalogram resolves at
#'     this sampling rate. A `peak_frequency` equal to it is saturated, not
#'     measured.
#'
#' @inherit calculate_peak_frequency references
#'
#' @seealso [calculate_peak_frequency()] for a single numeric vector,
#'   [calculate_dominant_frequency()] for the frequency carrying the most
#'   power, which is a different quantity.
#'
#' @examples
#' \dontrun{
#' egm <- read_wfdb("record", "path", "ann", units = "physical")
#'
#' # One window of interest per beat, numbered as in the record
#' beats <- get_windows(
#'   egm,
#'   by = by_beat(before = 100, after = 150, channel = 1, adjust_sample_indices = FALSE)
#' )
#' extract_peak_frequency(beats, channels = c("ABL D", "CS 1-2"))
#' }
#'
#' @export
extract_peak_frequency <- function(
  object,
  channels = NULL,
  threshold = 0.2,
  min_amplitude = 0.04
) {
  windows <- if (is_EGM(object)) list(object) else as_window_list(object, "object")
  if (length(windows) == 0) {
    stop("`object` holds no windows to measure", call. = FALSE)
  }
  if (!is.null(channels) && (!is.character(channels) || length(channels) == 0 || anyNA(channels))) {
    stop("`channels` must be a character vector of channel names, or NULL", call. = FALSE)
  }
  validate_peak_frequency_settings(threshold, min_amplitude)

  if (is.null(channels)) {
    labels <- setdiff(names(windows[[1]]$signal), "sample")
    channels <- labels[is.na(canonical_leads(labels))]
    if (length(channels) == 0) {
      stop(
        "Every channel of `object` is a surface ECG lead, on which peak ",
        "frequency is not defined. Name the channels to measure in `channels` ",
        "to measure them anyway.",
        call. = FALSE
      )
    }
  }

  rows <- lapply(seq_along(windows), function(i) {
    window <- windows[[i]]
    labels <- setdiff(names(window$signal), "sample")

    absent <- setdiff(channels, labels)
    if (length(absent) > 0) {
      stop(
        "Window ", i, " has no channel ", paste(absent, collapse = ", "),
        ". Available: ", paste(labels, collapse = ", "),
        call. = FALSE
      )
    }

    if (min_amplitude > 0) {
      if (signal_units(window) != "physical") {
        stop(
          "`min_amplitude` is a voltage in mV, and window ", i, " holds ",
          "digital ADC counts. Read the record with `units = \"physical\"`, ",
          "or set `min_amplitude = 0` to measure without the gate.",
          call. = FALSE
        )
      }
      # By position: header rows follow the signal columns, while the header
      # labels are normalised when a window is cut and no longer match them.
      units <- as.character(window$header$ADC_units[match(channels, labels)])
      if (!all(units %in% "mV")) {
        stop(
          "`min_amplitude` is a voltage in mV, and window ", i, " holds ",
          "values in ", paste(unique(units), collapse = ", "), ". Convert ",
          "them to mV, or set `min_amplitude = 0` to measure without the gate.",
          call. = FALSE
        )
      }
    }

    rate <- frequency(window)
    data.table::rbindlist(lapply(channels, function(ch) {
      pf <- calculate_peak_frequency(
        window$signal[[ch]],
        frequency = rate,
        threshold = threshold,
        min_amplitude = min_amplitude
      )
      data.table::data.table(
        window = i,
        channel = ch,
        peak_frequency = pf$peak_frequency,
        sample = window$signal$sample[pf$index],
        frequency_ceiling = pf$frequency_ceiling
      )
    }))
  })

  data.table::rbindlist(rows)[]
}

#' Calculate the peak frequency of an electrogram
#'
#' @description
#'
#' `r lifecycle::badge("experimental")`
#'
#' Returns the highest frequency at which a signal carries appreciable wavelet
#' energy, and the sample at which it does, following the peak frequency
#' definition of a St. Jude Medical patent (US 12,167,917) thought to underlie
#' the peak frequency annotation of Abbott's EnSite X system.
#'
#' @details
#'
#' # Definition
#'
#' The patent computes a continuous wavelet transform of the electrogram with
#' a "high time-resolution mother wavelet, such as a Paul wavelet", and traces
#' at each instant the highest frequency whose energy exceeds a noise threshold,
#' "such as a normalized value of about 0.2":
#'
#' \deqn{L(t) = \max \{ f : G(f, t) > \mathrm{threshold} \}}
#'
#' The peak frequency is the maximum of \eqn{L(t)}, and the time of that maximum
#' is the annotation. It is not the frequency carrying the most power, which is
#' the dominant frequency ([calculate_dominant_frequency()]) and sits far lower.
#'
#' The patent does not say what the energy is normalised against. An earlier
#' St. Jude patent (US 10,758,147) normalises it to a maximum of 1 over the
#' analysis window, and that is assumed here. Scaling the signal therefore
#' leaves the peak frequency unchanged; changing the relative size of two
#' deflections in the window does not.
#'
#' # What is not Abbott's
#'
#' The shipped algorithm is proprietary, and the patent leaves most of its
#' parameters open. Where it is silent the choices here are conventions, not
#' reproductions:
#'
#' - The wavelet is Paul of order 4, the Torrence and Compo default, and the
#'   smallest scale is twice the sampling interval, the default of their
#'   software. Together they put the top of the scale grid at 716 Hz at
#'   2000 Hz, the ceiling reported for EnSite peak frequencies, which is the
#'   only evidence for either and constrains them jointly. Torrence and
#'   Compo's own rule, a smallest scale whose Fourier period is near twice the
#'   sampling interval, would put the top at the Nyquist frequency instead.
#' - Scales step by 1/32 octave, about 2% in frequency. Frequency is the
#'   Fourier frequency of each scale, \eqn{(2m + 1) / (4 \pi s)}.
#' - Energy is \eqn{|W|^2}. Another convention - \eqn{|W|}, or a scale bias
#'   correction - moves every value.
#' - The line through the first and last samples is subtracted, which removes
#'   a baseline offset and linear drift and leaves no step for the zero padding
#'   to add, so no cone of influence is masked. A boundary that cuts through a
#'   deflection still registers as a sharp one, so place both boundaries on
#'   isoelectric baseline.
#' - Where several samples reach the peak frequency, the annotation is the one
#'   with the most energy at that frequency.
#'
#' The amplitude gate of 0.04 mV is the one Tonko et al. report for the EnSite
#' algorithm; how the system applies it is not published.
#'
#' # Comparing values
#'
#' The top of the scale grid is \eqn{(2m + 1) f_s / (8 \pi)}, about 0.36 of the
#' sampling rate: 358 Hz at 1000 Hz and 716 Hz at 2000 Hz. It is set by the
#' smallest scale rather than by the recording, which holds content up to half
#' the sampling rate. Below it, 1000 Hz and 2000 Hz recordings of the same
#' deflection agree; above it, the 1000 Hz one saturates, so the published
#' cut-offs above 358 Hz cannot be reached there. Resampling to a higher rate
#' with [change_frequency()] raises the ceiling, but the values do not then
#' match a native recording.
#'
#' A stationary tone does not return its own frequency: the Paul wavelet
#' responds over a broad band, and a tone at \eqn{f_0} returns a peak frequency
#' of about \eqn{1.9 f_0}. Published cut-offs - 200 to 250 Hz for ventricular
#' substrate, higher in the atria - move with the catheter, the electrode
#' spacing, the filter settings and the rhythm, and none of them was derived on
#' this implementation.
#'
#' Low-frequency content in the window sets the normaliser, so a large
#' far-field deflection, or baseline wander that is not linear, lowers the peak
#' frequency of everything else in the window. The signal is not filtered here;
#' high-pass it first, as the mapping system does (30 Hz in Mayer et al.).
#'
#' White noise has energy at every frequency, so a window holding nothing but
#' noise usually returns the ceiling. The amplitude gate catches only
#' low-amplitude noise; blank pacing stimuli and ablation artefact before
#' measuring.
#'
#' @param x Numeric vector of one bipolar or omnipolar electrogram, spanning
#'   the window of interest.
#' @param frequency Sampling frequency in Hz.
#' @param threshold The share of the window's maximum wavelet energy a
#'   frequency must exceed to count. Default 0.2, the value given in the
#'   patent. Lower values admit noise and raise the peak frequency.
#' @param min_amplitude The peak-to-peak amplitude below which a window is not
#'   measured, in the units of `x`, which should be mV. Default 0.04, the gate
#'   Tonko et al. report for the EnSite algorithm. `0` measures every window.
#'
#' @return A named `list`:
#'
#'   - `peak_frequency` - the peak frequency in Hz, `NA` below `min_amplitude`
#'     or where the window holds no wavelet energy, as a flat one does.
#'   - `index` - the position in `x` at which it occurs, `NA` where
#'     `peak_frequency` is.
#'   - `frequency_ceiling` - the top of the scale grid at this sampling rate,
#'     in Hz. A `peak_frequency` equal to it is saturated, not measured.
#'
#' @references
#' Relan J, Kim S, Hagfors M, Deno DC. System and method for detection and
#' mapping of near field conduction in scar tissue. US Patent 12,167,917 B2.
#' St. Jude Medical, Cardiology Division, Inc.; 2024.
#' <https://patents.google.com/patent/US12167917B2/en>
#'
#' Relan JS, Afonso VX. Methods and systems for mapping cardiac activity. US
#' Patent 10,758,147 B2. St. Jude Medical, Cardiology Division, Inc.; 2020.
#' <https://patents.google.com/patent/US10758147B2/en>
#'
#' Torrence C, Compo GP. A practical guide to wavelet analysis. *Bulletin of the
#' American Meteorological Society*. 1998;79(1):61-78.
#' \doi{10.1175/1520-0477(1998)079<0061:APGTWA>2.0.CO;2}
#'
#' Tonko JB, Lozano C, Moreno J, Chow A, Dhinoja M, Lambiase PD. Near-field
#' detection and peak frequency metric for substrate and activation mapping of
#' ventricular tachycardias in two- and three-dimensional circuits. *Europace*.
#' 2024;26(7):euae154. \doi{10.1093/europace/euae154}
#'
#' Mayer J, Al-Sheikhli J, Niespialowska-Steuden M, et al. Detailed analysis of
#' electrogram peak frequency to guide ventricular tachycardia substrate
#' mapping. *Europace*. 2024;26(10):euae253. \doi{10.1093/europace/euae253}
#'
#' Payne JE, Woods C, Elshazly MB, et al. A novel automated peak frequency
#' annotation algorithm for identifying deceleration zones and ventricular
#' tachycardia ablation sites. *Heart Rhythm*. 2024;21(1):27-33.
#' \doi{10.1016/j.hrthm.2023.10.014}
#'
#' Taguchi Y, Matsumoto K, Inoue M, Yamada Y, Hosoda J, Ishikawa T. Revealing an
#' intramural layered boundary in a case of ventricular tachycardia via window
#' adjustment and peak frequency analysis. *HeartRhythm Case Reports*. 2026.
#' \doi{10.1016/j.hrcr.2026.01.018}
#'
#' @seealso [extract_peak_frequency()] for the channels and windows of an
#'   `EGM`, [calculate_dominant_frequency()] for the frequency carrying the
#'   most power.
#'
#' @examples
#' # A biphasic deflection with a 2 ms standard deviation, sampled at 2000 Hz
#' t <- seq(-0.1, 0.1, by = 1 / 2000)
#' x <- -t * exp(-t^2 / (2 * 0.002^2)) / 0.002
#' calculate_peak_frequency(x, frequency = 2000)
#'
#' @export
calculate_peak_frequency <- function(
  x,
  frequency,
  threshold = 0.2,
  min_amplitude = 0.04
) {
  if (!is.numeric(x) || length(x) < 8) {
    stop("`x` must be a numeric vector of at least 8 samples", call. = FALSE)
  }
  if (!is.numeric(frequency) || length(frequency) != 1 || !is.finite(frequency) || frequency <= 0) {
    stop("`frequency` must be a single positive number of Hz", call. = FALSE)
  }
  validate_peak_frequency_settings(threshold, min_amplitude)
  refuse_holes(x, "A peak frequency")

  paul_order <- 4L
  result <- list(
    peak_frequency = NA_real_,
    index = NA_integer_,
    frequency_ceiling = paul_fourier_frequency(2 / frequency, paul_order)
  )

  if (diff(range(x)) < min_amplitude) {
    return(result)
  }

  scalogram <- paul_scalogram(x, frequency, order = paul_order)
  energy <- scalogram$energy
  peak <- max(energy)
  if (!(peak > 0)) {
    return(result)
  }

  # Scales ascend, so frequencies descend: the highest frequency above the
  # threshold at each sample is the first column above it in that row.
  above <- energy > threshold * peak
  any_above <- rowSums(above) > 0
  first_above <- max.col(above, ties.method = "first")
  top <- min(first_above[any_above])

  candidates <- which(any_above & first_above == top)
  result$peak_frequency <- scalogram$frequency[top]
  result$index <- candidates[which.max(energy[candidates, top])]
  result
}

#' Check the settings shared by the peak frequency functions
#' @noRd
validate_peak_frequency_settings <- function(threshold, min_amplitude) {
  if (!is.numeric(threshold) || length(threshold) != 1 || !is.finite(threshold) || threshold <= 0 || threshold >= 1) {
    stop("`threshold` must be a single number between 0 and 1", call. = FALSE)
  }
  if (!is.numeric(min_amplitude) || length(min_amplitude) != 1 || !is.finite(min_amplitude) || min_amplitude < 0) {
    stop("`min_amplitude` must be a single non-negative number", call. = FALSE)
  }
}

#' Paul wavelet scalogram
#'
#' @description Wavelet energy of `x` at every sample and scale, computed in the
#'   Fourier domain after Torrence and Compo.
#'
#' @param x Numeric vector.
#' @param frequency Sampling frequency in Hz.
#' @param order Order `m` of the Paul wavelet.
#' @param dj Scale spacing in octaves.
#'
#' @return A list with `energy`, a samples-by-scales matrix of \eqn{|W|^2}, and
#'   `frequency`, the Fourier frequency of each scale in Hz, descending.
#'
#' @noRd
paul_scalogram <- function(x, frequency, order = 4L, dj = 1 / 32) {
  # Torrence and Compo (1998), section 3 and Table 1:
  #   W(s, t) = IFFT[ xhat(w) * psihat(s * w) * sqrt(2 * pi * s / dt) ]
  #   psihat(s * w) = C_m * (s * w)^m * exp(-s * w), zero for w <= 0
  #   s_j = s0 * 2^(j * dj), j = 0 .. floor(log2(N * dt / s0) / dj)
  #   Fourier frequency of scale s: f = (2m + 1) / (4 * pi * s)
  # s0 = 2 * dt is the default of their software. C_m = 2^m / sqrt(m * (2m - 1)!)
  # and the 1/N of the forward transform are dropped, since the energy is
  # normalised.
  n <- length(x)
  dt <- 1 / frequency

  # The line through the end points leaves both ends at zero, so the zero
  # padding adds no step, and takes a baseline offset or linear drift with it.
  x <- x - seq(x[1], x[n], length.out = n)

  n_fft <- 2^ceiling(log2(n))
  k <- seq_len(n_fft) - 1
  omega <- 2 * pi * ifelse(k <= n_fft / 2, k, k - n_fft) / (n_fft * dt)
  # Clamped at zero before `exp()`, which would otherwise overflow on the
  # negative frequencies the analytic wavelet discards.
  omega <- pmax(omega, 0)

  s0 <- 2 / frequency
  scales <- s0 * 2^(seq.int(0, floor(log2(n * dt / s0) / dj)) * dj)

  # ponytail: holds several n_fft-by-scales matrices at once, fine for a window
  # of interest, about 4 GB for a whole record at 60 s and 2 kHz; compute scale
  # by scale with a running maximum if whole records need measuring.
  sw <- outer(omega, scales)
  psi <- sweep(sw^order * exp(-sw), 2, sqrt(2 * pi * scales / dt), `*`)
  transform <- stats::mvfft(stats::fft(c(x, numeric(n_fft - n))) * psi, inverse = TRUE)
  energy <- Mod(transform[seq_len(n), , drop = FALSE])^2

  list(energy = energy, frequency = paul_fourier_frequency(scales, order))
}

#' Fourier frequency of a Paul wavelet scale
#'
#' @description One expression shared by the scale grid and the ceiling, so a
#'   saturated peak frequency compares equal to the ceiling.
#'
#' @noRd
paul_fourier_frequency <- function(scale, order) {
  (2 * order + 1) / (4 * pi * scale)
}
