# Changelog

## version 0.6.5

- R/PEC_sw_exposit.R: Support missing Koc in drainage function. Instead
  of an error, an `NA` value is returned, with a warning. Such a warning
  is also added to the runoff function. For the drainage periods
  “spring” and “autumn”, the dates given in the Exposit documentation
  (spring/summer lasting from April 1 to October 31, autumn/winter from
  November 1 to March 31) are added to our documentation.

- Add a `one_box` method for `mkinmod` objects to facilitate generating
  `sawtooth` curves also for metabolites

- R/pfm_degradation.R: Fix using an mkinmod model and add an SFO-SFO
  example

- R/PEC_sw_drift.R: Support specifying units for distances and widths
  using the units package.

- R/TOXSWA_cwa.R: Adapt to readr (\>= 2.2.0) requiring to wrap literal
  input as used for reading .out files with I().

- R/PEC_sw_drainage_UK.R: Create a function `drainage_date_UK` that does
  not only respect the beginning of the drainage period on 1 October,
  but also the end of the drainage period on 30 April, and use it for
  determining the degradation time. Applications early in the year
  before 1 May will now correctly be calculated without degradation
  time.

- R/PEC_sw_drift.R: Vectorise the function not only with respect to
  distances, rates and water depths, but also with respect to crop
  groups. Closes issue [\#2](https://github.com/jranke/pfm/issues/2)
  reported by Julian Klein ([@juklei](https://github.com/juklei)).

## version 0.6.4

- R/PEC_sw_drainage_uk.R: Fix a bug preventing the function to work of
  `latest_application` is set to 29 February. Also, make this function
  correctly deal with units.

- R/twa.R: Fix a bug in plotting one-box models of class `one_box` that
  affected plots that displayed a time weighted average.

- R/PEC_sw_drainage_uk.R: Fix a bug leading to increased PEC values in
  the case the application date is after the beginning of the drainage
  period and `soil_DT50` was specified.

## version 0.6.3

- R/{PEC_sw_drift,PEC_sw_exposit_runoff,PEC_sw_sed}.R: Make use of the
  `units` package.

- R/PEC_sw_drift.R: Change argument name from ‘crop_group_focus’ to
  ‘crop_group_RF’, in order to make it easier to understand the relation
  to the ‘drift_data’ argument.
