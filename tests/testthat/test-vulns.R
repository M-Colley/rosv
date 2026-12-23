with_mock_dir('osv_vulns_req', {
  test_that("Can run mid level vulns query...", {

    expect_true(is_rosv(osv_vulns("RSEC-2023-8", parse = FALSE)))
    expect_true(is_rosv(osv_vulns("RSEC-2023-8", parse = TRUE)))
    expect_true(is_rosv(osv_vulns("RSEC-2023-8", cache = TRUE)))
    expect_true(is_rosv(osv_vulns("RSEC-2023-8", cache = FALSE)))

    expect_true(is_rosv(osv_vulns(c("RSEC-2023-8", "PYSEC-2021-387"), parse = FALSE)))
    expect_true(is_rosv(osv_vulns(c("RSEC-2023-8", "PYSEC-2021-387"), parse = TRUE)))
    expect_true(is_rosv(osv_vulns(c("RSEC-2023-8", "PYSEC-2021-387"), cache = TRUE)))
    expect_true(is_rosv(osv_vulns(c("RSEC-2023-8", "PYSEC-2021-387"), cache = FALSE)))

  })
})

without_internet({
  test_that("osv_vulns handles empty vuln_ids vector", {
    empty_parsed <- osv_vulns(character(0), parse = TRUE, cache = FALSE)
    expect_true(is_rosv(empty_parsed))
    expect_equal(get_content(empty_parsed), data.frame())

    empty_raw <- osv_vulns(character(0), parse = FALSE, cache = FALSE)
    expect_true(is_rosv(empty_raw))
    expect_equal(get_content(empty_raw), list())
  })
})
