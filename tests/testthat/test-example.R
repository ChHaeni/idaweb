test_that('example test', {

  expect_true(
    'met_search' %in% getNamespaceExports('idaweb')
  )

  expect_true(
    'get_data' %in% getNamespaceExports('idaweb')
  )

})
