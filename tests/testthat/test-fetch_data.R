test_that("Boundary cap error triggers on oversized inputs", {
  # Expect error when input area exceeds 200 sq km cap
  expect_error(check_boundary_cap(bbox_area_sqkm = 250, max_sq_km = 200))
})

