#' Write Dockerfile
#'
#' @param file Output Dockerfile.
#'
#' @return File path.
#' @export

write_dockerfile <- function(file = "Dockerfile"){

    txt <- paste0(
        "FROM rocker/r-ver:4.4.1\n\n",
        "RUN apt-get update && apt-get install -y \\\n",
        "    libcurl4-openssl-dev \\\n",
        "    libssl-dev \\\n",
        "    libxml2-dev \\\n",
        "    git \\\n",
        "    pandoc \\\n",
        "    && rm -rf /var/lib/apt/lists/*\n\n",
        "RUN R -e \"install.packages(c('devtools','remotes','DoubleML','mlr3','ggplot2'))\"\n\n",
        "COPY . /OptiDML\n",
        "WORKDIR /OptiDML\n\n",
        "RUN R -e \"devtools::install('.')\"\n\n",
        "CMD [\"R\"]\n"
    )

    writeLines(txt, file)

    file
}
