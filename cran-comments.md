This is a resubmission of emayili 0.9.4, which has not been published on CRAN.

Changes addressing the incoming pre-tests:

- Replaced obsolete and redirected documentation URLs with current canonical URLs.
- Replaced Yahoo and AOL account-login links with public app-password help pages.
- Excluded man-roxygen from the source package using .Rbuildignore.
- Declared https://ropensci.r-universe.dev in Additional_repositories for gpg.

The optional gpg package has been archived on CRAN but remains available from
its upstream rOpenSci R-universe repository. It is used only for explicitly
requested PGP signing/encryption, guarded by requireNamespace(), and is not
required to install or use the other package features. Encryption tests skip
when gpg is unavailable. This dependency is retained to preserve existing encryption support. The
incoming NOTE about a dependency outside mainstream repositories is expected.

The original TRE compilation error and Rd-contents NOTE are fixed in 0.9.4.

Validation on Ubuntu 24.04, R 4.3.3:

- R CMD check --as-cran --no-manual: 0 errors, 0 warnings, 3 NOTEs.
- Incoming feasibility NOTE: optional gpg dependency; availability from the
  declared Additional_repositories URL is confirmed by R CMD check.
- Local environment NOTEs: suggested cld2 and Microsoft365R are not installed;
  system time verification was unavailable.
- Top-level files, documentation and examples: OK.
- urlchecker::url_check(): all URLs are correct.
- Focused address-compliance tests: 11 assertions passed.

Windows and Debian R-devel pre-tests have not been rerun for this resubmission.
