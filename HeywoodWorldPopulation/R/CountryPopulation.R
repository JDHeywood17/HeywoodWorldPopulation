#' Plot UN Country Population Estimates
#'
#' Generates a line graph of estimated annual population from 1950 to 2020
#' for a specified country in the WorldPopulation dataset.
#'
#' @param country_name A character string specifying the exact country name.
#' @return A \code{ggplot} object displaying Year against Population.
#' @importFrom magrittr %>%
#' @examples
#' CountryPopulation('Italy')
#' @export
CountryPopulation <- function(country_name) {
  if (!(country_name %in% WorldPopulation$Country)) {
    stop('Country not found in dataset.')
  }

  p <- WorldPopulation %>%
    dplyr::filter(Country == country_name) %>%
    ggplot2::ggplot(ggplot2::aes(x = Year, y = Population)) +
    ggplot2::geom_line(color = 'black', size = 1) +
    ggplot2::labs(
      x = 'Year',
      y = 'Population',
      title = country_name
    ) +
    ggplot2::theme_bw()

  return(p)
}
