## R CMD check results

0 errors | 0 warnings | 0 notes


## revdepcheck results

We checked 84 reverse dependencies, comparing R CMD check results across CRAN and dev versions of this package.

 * We saw 0 new problems
 * We failed to check 0 packages


## Notes on this release

* The existing NOTE about the `Author` field differing from that derived from `Authors@R` persists on r-devel Linux flavors; it is due to how ORCID comments are rendered and does not indicate a problem.
* CRAN incoming checks flag Posit's ROR ID `03wc8by49` as "possibly invalid"; it is valid and resolves to https://ror.org/03wc8by49 (Posit Software, PBC).
* One URL in the README (`articles/github-actions.html`) currently 404s on the pkgdown site because the new `github-actions` vignette has not yet been deployed; the site is rebuilt upon release.
