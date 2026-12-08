# About

`R` code for manuscript _A mixture multiverse replication approach to explore estimand differences between studies: Application to the effects of discontinuing versus initiating ADHD pharmaceutical treatment_ (Varnet Pérez & Biele, 2026), included as third article in my PhD dissertation and now submitted for publication as a corrected updated version.

Consists of three scripts:

- `main_mixture_multiverse.R`: This is the main script that processes the data and runs the multiverses. It thus cannot be run by the user, as it requires access to sensitive data which is not shared in the present repository. This script outputs a `dt_multiverse` RDS object which is a `data.table` including the results from the mixture multiverse analysis. Additionally, it also produces a `treatment_distribution.RDS` object that has the frequency table of the KHF study treatment operationalization applied to the Norwegian sample. Both files are stored in the `input` folder in the present repository.
- `process_dt_multiverse.R`: This script processes the multiverse output `dt_multiverse` to produce all Figures and Tables included in the manuscript. Since it works only with aggregated results, this script can be run by the user as all necessary files are included.
- `treatment_pattern_distribution.R`: This script processes the output `treatment_distribution.RDS` to produce Figure 3 in the manuscript, the bar chart comparing treatment group distributions between the original KHF study and its replication in the Norwegian sample.

## Difference between submitted version and thesis version

An error in the implementation of the treatment operationalization in the original thesis version script was found (a ninety days cut-off had been coded as thirty days). Thus, the thesis results did not reflect a replication of the study in the Norwegian population. The error has been corrected in the submitted version. Other errors have also been corrected:

- Treatment operationalization no longer uses strict inequalities, in line with the original KHF study; i.e.
  `<= 90` instead of `< 90`.
- Unintended exclusion of observations with missing GPA for all universes, given a difference in how `data.table` deals with conjunction of logical conditions versus the use of `%in%`
- There was a swapped mapping of the washout and non-washout groups due to the default ordering alphabetical ordering of logical factors.
- 'Mirroring' of confidence intervals had an error in implementation.
- Expected sign has been added as a visualization layer in Hamming plots.
- Further restricted universes with KHF treatment operationalization to birth cohorts up to 2004, since 2005--2007 did not have a full follow-up until grade 10
