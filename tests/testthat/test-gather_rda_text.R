test_that("gather_rda_text extracts data from figure and table", {
  
  plot_biomass(example_data,
               module = "TIME_SERIES",
               make_rda = T,
               figures_dir = tempdir())
  table_landings(example_data, 
                 make_rda = T, 
                 tables_dir = tempdir())
  
  gather_rda_text(tempdir())
  
  exported_text <- file.path(tempdir(), "all_captions_alttext.csv")
  expect_true(file.exists(exported_text))
  
  exp_text <- read.csv(exported_text)
  
  expect_equal(exp_text[1,3], "Line graph showing biomass time series. The x axis shows the year, which spans from 1874 to 2034. The y axis shows biomass in kg, which spans from 5420.45 to 42648.7.")
  expect_equal(exp_text[2,2], "Landed catch by fleet and year in kg.")
  
})
