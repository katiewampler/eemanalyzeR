2026-12-16 16:03
Data processed using eemanalyzeR 1.4.2.9000 package in R.
For details on processing steps, indices, and QA/QC flags see the package website: https://katiewampler.github.io/eemanalyzeR/articles/output-documentation.html
______________________________

2026-12-16 16:03:50: blanks were subtracted from data via 'subtract_blank' function

2026-12-16 16:03:51: scattering lines removed via 'remove_scattering' function
   function parameters:
	 type: c(TRUE, TRUE, TRUE, TRUE)
	 width: c(16, 3, 30, 10)
	 interpolate: c(TRUE, TRUE, FALSE, FALSE)
	 method: 1
	 cores: 1

2026-12-16 16:03:51: data was corrected for inner filter effects via 'ife_correct' function
   function parameters:
	 cuvle: 1

2026-12-16 16:03:51: EEMs data was normalized for raman area via 'raman_normalize' function

2026-12-16 16:03:51: EEMs data was corrected for dilutions via 'correct_dilution' function

2026-12-16 16:03:51: Absorbance data was corrected for dilutions via 'correct_dilution' function

2026-12-16 16:03:51: EEMs data were cropped using the 'eemR::eem_cut' function
   function parameters:
	 ex_clip: c(247, 450)
	 em_clip: c(247, 600)

2026-12-16 16:03:53: Absorbance and fluorescence indices were calculated using the 'get_indices' function
   function parameters:
	 index_method: eemanalyzeR
	 return: wide
	 cuvle: 1
	 qaqc_dir: C:/Users/wampleka/Documents/Projects/eemanalyzeR/inst/extdata

2026-12-16 16:03:51: Fluorescence indices were checked against method detection limits (MDL) using method default
Absorbance indices were checked against method detection limits (MDL) using method default

2026-12-16 16:03:53: 10% (n=10) of the absorbance indices were greater than 20% of the long-term check standard
27% (n=22) of the fluorescence indices were greater than 20% of the long-term check standard

