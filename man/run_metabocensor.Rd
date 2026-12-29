\name{run_metabocensor}
\alias{run_metabocensor}
\title{Run the MetaboCensoR Application}
\usage{
run_metabocensor(max_size_gb = 5, ...)
}
\arguments{
\item{max_size_gb}{Numeric. The maximum allowed file upload size in GBs. Defaults to 5.}

\item{\dots}{Additional arguments passed to \code{\link[shiny]{runApp}}.}
}
\description{
Run the MetaboCensoR application locally in R.
Alternatively, access the server-hosted
\href{https://plyush1993-metabocensor.share.connect.posit.cloud/}{Posit Connect deployment}
or the browser-based
\href{https://plyush1993.github.io/MetaboCensoR-shinylive/}{Shinylive deployment},
which requires no R installation.\cr
Running the application locally in R is recommended for performance and stability.
}
\references{
Plyushchenko I.V. & Luzzatto-Knaan T. "MetaboCensoR: A Shiny Application for Data Filtering in Untargeted LC-MS Metabolomics to Enhance Interpretability" bioRxiv 2026.07.02.735197
\href{https://doi.org/10.64898/2026.07.02.735197}{DOI}.
}
\examples{
\dontrun{
# Launch the MetaboCensoR application with default settings (5GB limit)
run_metabocensor()

# Launch the application allowing up to 10GB for file uploads
run_metabocensor(max_size_gb = 10)
}
}
