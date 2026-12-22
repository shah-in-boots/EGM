# EGM 0.3.0

Breaking release. Plotting leaves the package, annotation channels are settled at the reader, and the fibrillatory-wave analysis is rebuilt against its cited methods.

## Breaking

* `ggm()`, `theme_egm*()` and the empty `add_annotations()` stub are removed, and `{ggplot2}` leaves Imports; plotting moves to the companion `{gram}` package.
* `set_wfdb_path()`, `find_wfdb_software()` and `find_wfdb_command()` are removed — nothing has shelled out since the readers and writers moved into C++.
* `window()` is `get_windows()`, `windowed` is `windows`, `is_windowed()` is `is_window_set()`, `windowed()` is `new_windows()`, and `window_by_rhythm()` is `by_rhythm()`.
* Removed: `standardize_windows()` (merged into `normalize_window()`), `resample_window()`, `resample_frequency`, `lapply.windowed()`.
* Annotations spanning more than one channel need a `channel`, and one they do not carry is an error; see `?channels`.
* An annotation file whose `channel` column runs `0 .. nsig-1` exactly is refused until `channel_zero` says whether it counts signals from 0 or from 1.
* `add_annotation()` resolves a channel given as a lead name to its signal number; it could never match a name before, and `write_annotation()` now refuses a table still holding one rather than writing it as channel 0.
* `read_muse()` sets `ADC_gain` from `<LeadAmplitudeUnits>`, so earlier conversions read 5× too large in physical units; the `.dat` was always right, and bundled `muse-sinus`, `muse-af`, `ecg` and `ecg-sinus` are corrected.
* A record with no usable sampling rate is an error, not `NA`.
* `change_frequency()` takes `to` first, and `from` defaults to the recorded rate.
* `pad_window()` pads with `NA`, not `0`.
* `median_window()` returns the fiducials that produced the beat, under `$annotation`.
* `as_ECG()` extracts the surface leads and errors where there are none.
* `vcg()` drops and counts an undelineated beat rather than failing the record.
* `extract_f_waves()` gains `channel` and no longer pools across channels, and loses `.force_all`.
* `extract_f_waves()` returns a plain named `list`; the `f_wave_analysis` class and its `print()` method are removed. Its contents are unchanged, and the diagnostics it printed are columns of `$features` and `$record`.
* `extract_f_waves()` no longer warns that a record does not look like atrial fibrillation. `record$af_like` still reports it; the warning that remains is the one for a regular ventricular response, where cancellation removes the atrial wave along with the QRST.
* `extract_f_waves()` and `analyze_atrial_signal()` no longer take `...`, which both documented as unused and which silently swallowed a misspelled argument; `min_beats` and `aberrancy_threshold` are named arguments now.
* `extract_f_waves()` cancellation fits each lead against its own and its adjacent leads' templates, not every lead's, which is Stridh and Sörnmo's model and keeps 82–88% of a known f wave against the all-lead fit's 43–62%.
* `spectrum` replaces `pooled_spectrum`, and the dominant frequency is read from V1 by default; `"pooled"` keeps the old behaviour, `"lead"` estimates one per lead, and a record without V1 errors where something needs the frequency.
* `f_amplitude` is the root-mean-square amplitude, not the peak-to-peak, which grew with TQ segment length and so carried a heart-rate confound; `f_amplitude_p2p` is still returned.
* `f_ratio` divides that RMS amplitude by the QRS excursion, which makes it the Alcaraz–Rieta group's normalised f-wave amplitude up to a factor of 100.
* `calculate_organization_index()` sums the dominant peak with its first four harmonics over 0.5–50 Hz, as Everett et al. and An et al. do; it summed one harmonic over 2.5–15 Hz, so values fall.
* `entropy_rate` defaults to 256 Hz, not 50, and entropy tolerance to 0.2 SD, not 3.5, with `m` 2 over a 4–10 Hz band.
* `harmonic_index` is renamed `harmonic_overlap`, since no paper defines the ratio and calling it an index implied otherwise.
* `record$spatial_dispersion` and `cancel_method = "adaptive_svd"` are removed; neither had a published counterpart, and the documentation already said not to use the latter.
* `calculate_approximate_entropy()` loses `implementation`; the R path was a slower copy of the C++ one and now lives in the tests.
* `calculate_welch_spectrum()`, `calculate_sample_entropy()` and `calculate_approximate_entropy()` error on a non-finite sample rather than dropping it and splicing two stretches that were never adjacent.
* `extract_f_waves()` errors where a record carries more than one usable annotator instead of reading the first, since a file-per-lead convention leaves `chan` at 0 and taking the first silently takes a lead.

## New

* `vcg()` — Kors transform to X, Y, Z cut at the wave boundaries, returning `loop` and `components` plus the GEH components under `method = "ventricular"`. Exported `kors` dataset.
* `by_beat()` — fixed span around a fiducial, equal lengths, nothing to pad.
* `by_pwave()` — P onset to QRS onset. `by_rhythm()` gains `reject_overlap`.
* `baseline_window()` — removes each window's isoelectric offset, to be done before reducing.
* `pad_window(pad_value = "edge")` — extends the nearest observed sample.
* `change_frequency()` — `linear`, `spline`, `step` or `polyphase`, anti-aliasing on downsampling. `map_windows()` replaces `lapply.windowed()`.
* `signal_units()` — digital or physical, carried through every transform; `write_wfdb()` refuses a signal contradicting its `units`.
* `window_dropped()` — candidates a strategy did not return, by reason.
* `channel_zero()`, `read_wfdb(channel_zero =)` and `write_annotation(channel_zero =)` — a file counting signals from 0 is renumbered on the way in so every table in memory counts from 1 with 0 global, and renumbered back on the way out.
* `ecg_leads()`, `lead_factor()`, `label_waves()` — display order, canonical lead names, and wave identity taken from the peak symbol inside each `(`…`)` rather than the WFDB `number` column.
* `record$rr_regular`, with a warning — cancellation eats a phase-locked atrial signal, so flutter reads as fibrillation.
* Per-lead `harmonic_overlap`, `on_harmonic` and `cancellation_residual`. Never read `dominant_rate` without `on_harmonic`.
* `calculate_sample_entropy()`, `calculate_welch_spectrum()`, `calculate_organization_index()`, `cancel_ventricular_signal()`.
* `entropy_input = "main_atrial_wave"` with `entropy_bandwidth`, computing sample entropy the way Alcaraz et al. tuned it rather than on the broadband cancelled signal, and `entropy_tolerance` to reach their `r = 0.25`.
* `extract_peak_frequency()` and `calculate_peak_frequency()` — peak frequency after the EnSite X annotation: the highest frequency whose normalised Paul-wavelet energy clears a threshold in the window of interest, and the sample it falls at.
  Abbott's parameters are unpublished, so the values are not calibrated against EnSite's, and at 1 kHz the scale grid tops out at 358 Hz.

## Updates

* {fs}, {checkmate} and {rlang} are no longer dependencies; their uses had base equivalents and `rlang::.data` was imported but never used.
* Leads order `I, II, III, AVR, AVL, AVF, V1`–`V6` as displayed, rather than alphabetically.
* `channel_criteria` is now `channel`, taking a number, a name (`"II"`), or `list(channel = )`.
* Windows cut from an `ECG` are `ECG`s, and provenance is `method` plus `history`.
* A heart rate outside 20–300 bpm warns.
* `?f_wave_diagnostics` records the provenance of every output — published, adapted, or specific to this package — with citations throughout.
* The documentation now says where each method departs from its citation: one harmonic versus four in the organisation index, the missing per-beat time shift and scaling in `"spatiotemporal"` cancellation, the static threshold in `detect_QRS()`, and the real variance reduction from pooling twelve leads.

## Bugs

* The bundled `ludb-ecg` record could not be read; its header still named the LUDB original's `1.dat`, so the record `?channels` documents had never been readable from an installed package.
* Every `print()` method dispatches again — `S7::method(print, ...)` at the top level of the package left a copy of `print` in the namespace that every `S3method()` directive then registered against.
* `frequency()` gains a `header_table` method; it reported 1 Hz for a 500 Hz record.
* The regular-rhythm warning survives `verbose = FALSE`, which had gated it along with the progress message in exactly the batch setting it exists for.
* TQ segments are read from a channel-resolved annotation; a per-lead annotator gave twelve overlapping copies of every segment, `tq_fraction` came back greater than one, and every amplitude feature was measured over the duplicates.
* `tq_segments()` identifies waves with `label_waves()`, so an annotator leaving `number` at zero no longer falls silently to the crude fixed exclusion window while still reporting `amplitude_window = "tq"`.
* `detect_QRS()` returns local maxima; both halves of the peak test compared a sample against a neighbour in the same direction, so it returned a threshold crossing ahead of the beat.
* Cancellation no longer steps at the edge of a beat window, where the taper was being divided out exactly wherever one window covered a sample.
* The QRS excursion behind `f_ratio` is measured before the bandpass, whose 30 Hz stop had made the divisor 4–37% small.
* `f_characteristics = "organization"` returns an organisation index; asking for it alone returned a table with no such column and said nothing.
* `extract_f_waves()` needs a `channel` for a multi-channel annotation even when `qrs_loc` is supplied, which the argument previously said it did not.
* Beat groups are never subtracted to zero or interpolated across.

# EGM 0.2.0

* Native C++ WFDB reader and writer — no external WFDB installation needed.
* Window suite: `median_window()`, `pad_window()`, `resample_window()`,
  `normalize_window()`.
* S7 `landmark` and `template` classes. `learn_template()` fits landmark phases
  from annotated examples; `warp_window()` aligns to a template with explicit
  missing, ambiguous and crossed-landmark policies. Adds an `S7` dependency.
* WFDB readers take times for `begin`/`end` and durations for `interval`.
  Ranges are half-open and clamp at the end of the study.
* `get_signal()` replaces `extract_signal()`; internal helpers lose the leading
  dot.
* `signal_table` accepts integer data.
* New `annotation-guide` vignette, expanded `wfdb-guide`.
* Removed `segmentation.R` and its vignette.
* Bug: `print()`/`format()` on `windowed` read a non-existent attribute and
  printed a blank window method.

# EGM 0.1.1

Second *CRAN* release.

* `ggm()` themes correctly for dark and light, without importing colors.
* Compatible with `{ggplot2}` v4.0.0.
* F wave extraction and analysis.
* Rudimentary windowing of signal by surface ECG.
* `read_prucka()` for CardioLab EP study recordings.

# EGM 0.1.0

First *CRAN* release — intracardiac electrograms and surface ECGs, their
visualization, and `WFDB` annotations.

* `egm` objects hold signal and metadata across three classes: `signal_table`
  (raw signal), `header_table` (metadata), `annotation_table` (labelled
  samples).
* `read_wfdb()`, `write_wfdb()`.
* `read_muse()` for GE MUSE v9 ECGs, `read_lspro()` for LabSystem Pro EGMs.
