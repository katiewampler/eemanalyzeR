Dear Konstanze, CRAN Maintainers,

Thanks for your careful review of our initial submission. We've detailed
responses to your initial feedback below:

> If there are references describing the methods in your package, please
> add these in the description field of your DESCRIPTION file in the
> form authors (year) \<doi:...\> authors (year) \<arXiv:...\> authors
> (year, ISBN:...) or if those are not available: \<https:...\> with no
> space after 'doi:', 'arXiv:', 'https:' and angle brackets for
> auto-linking. (If you want to add a title as well please put it in
> quotes: "Title")

Thank you. These methods have not yet been described in publication.

> "Using foo\:::f instead of foo::f allows access to unexported objects.
> This is generally not recommended, as the semantics of unexported
> objects may be changed by the package author in routine maintenance."
> Please omit one colon. -\> Used \::: in documentation:
> man/meta_check.Rd: metadata \<- eemanalyzeR\:::meta_check(metadata)

Thank you, this function is exported and didn't need the three colons,
we've removed the extra colon in man/meta_check.Rd.

> We see: Unexecutable code in
> eemanalyzeR/vignettes/custom-process-steps.Rmd: unexpected '\>': \>
> Unexecutable code in eemanalyzeR/vignettes/getting-started.Rmd:
> unexpected '\>': \> 

I think warnings about unexecutable code have been fixed, although I was unable to reproduce those. 
If they remain are you able to provide any additional detail to help with resolving this issue?

> You write information messages to the console that cannot be easily
> suppressed. It is more R like to generate objects that can be used to
> extract the information a user is interested in, and then print() that
> object. Instead of print()/cat() rather use message()/warning() or
> if(verbose)cat(..) (or maybe stop()) if you really have to write text
> to the console. (except for print, summary, interactive functions) -\>
> R/utils-qaqc.R, R/utils-readme.R

- The use of `cat` in `R/utils-readme.R` is used to format a readme file
  for file export. We have made the function internal and it is only
  used for that purpose.
- We also used `cat` in `R/utils-qaqc.R` as part of an interactive
  function (if running code interactively the user must specify which
  method to use). Based on the info you provided (i.e., *except for
  print, summary, interactive functions*) it appears this is a
  permissible use, but let us know if that is incorrect.

> Please ensure that your functions do not write by default or in your
> examples/vignettes/tests in the user's home filespace (including the
> package directory and getwd()). This is not allowed by CRAN policies.
> Please omit any default path in writing functions. In your
> examples/vignettes/tests you can write to tempdir().

- We have removed the default `output_dir` for `export_eems()` so the user must now
specify where to save the data to. 
- Additionally, we removed the start up function `.check_eemanalyzeR_install()` which 
would create a fresh config file in `AppData/Local/eemanalyzeR/eemanalyzeR` on package load. Now
to create a config file in that location, the user is prompted to run `reset_user_config` or use the
default package configuration.
- We double checked all examples, tests, and vignettes to ensure they are no longer writing to the user's home filespace. 
- I believe we have satisified this requirement but let us know if there are additional concerns. 
