with_mock_dir('is_pkg_vul', {
  test_that("Returns named vectors with correct logic", {
    expect_equal(is_pkg_vulnerable(c('dask', 'data.table'), c('PyPI', 'CRAN')), c(dask = TRUE, data.table = FALSE))
    expect_equal(is_pkg_vulnerable(rep('readxl', 2), rep('CRAN', 2), version = c('1.4.1', '2.0.0')), c(readxl = TRUE, readxl = FALSE))
    })
})

with_mock_dir('osv_count_vul', {
  test_that("Returns named vectors with correct vuln counts", {
    expect_equal(osv_count_vulns(c( 'data.table'), c( 'CRAN')), c(data.table = 0))
    expect_equal(osv_count_vulns(c('dask', 'data.table'), c('PyPI', 'CRAN')), c(dask = 1, data.table = 0))
    expect_equal(osv_count_vulns(rep('dask',3), rep('PyPI',3), version = c('2.8.0', '9999', '2021.8.0')), c(dask = 1, dask = 0, dask = 1))
    expect_equal(osv_count_vulns(rep('readxl', 2), rep('CRAN', 2), version = c('1.4.1', '2.0.0')), c(readxl = 1, readxl = 0))
  })
})

with_mock_dir('osv_query_empty', {
  test_that("Empty osv_query results return empty rosv_query data.frame", {
    batch_all <- osv_query(name = c('Rcpp', 'odbc'), ecosystem = rep('CRAN', 2), cache = FALSE)
    expect_s3_class(batch_all, c('rosv_query', 'data.frame'))
    expect_equal(nrow(batch_all), 0)

    batch_filtered <- osv_query(name = c('Rcpp', 'odbc'), ecosystem = rep('CRAN', 2), all_affected = FALSE, cache = FALSE)
    expect_s3_class(batch_filtered, c('rosv_query', 'data.frame'))
    expect_equal(nrow(batch_filtered), 0)

    single_all <- osv_query(name = 'Rcpp', ecosystem = 'CRAN', cache = FALSE)
    expect_s3_class(single_all, c('rosv_query', 'data.frame'))
    expect_equal(nrow(single_all), 0)

    single_filtered <- osv_query(name = 'Rcpp', ecosystem = 'CRAN', all_affected = FALSE, cache = FALSE)
    expect_s3_class(single_filtered, c('rosv_query', 'data.frame'))
    expect_equal(nrow(single_filtered), 0)
  })
})
