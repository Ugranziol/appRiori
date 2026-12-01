citation_message <- function() {
  paste0(
    "If you use appRiori, please cite:\n",
    "  Granziol, U., Rabe, M., Gallucci, M., Spoto, A., & Vidotto, G. (2025).\n",
    "  Not another post hoc paper: A new look at contrast analysis and planned\n",
    "  comparisons. Advances in Methods and Practices in Psychological Science,\n",
    "  8(1). https://doi.org/10.1177/25152459241293110\n",
    "Use citation(\"appRiori\") for the BibTeX entry."
  )
}

.onAttach <- function(libname, pkgname) {
  packageStartupMessage(citation_message())
}
