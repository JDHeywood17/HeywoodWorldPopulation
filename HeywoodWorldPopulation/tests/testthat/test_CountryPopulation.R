test_that('CountryPopulation validates country names properly', {
  expect_error(CountryPopulation('NotACountry'))
  expect_error(CountryPopulation('Atlantis'))
  expect_is(CountryPopulation('Italy'), 'ggplot')
})
