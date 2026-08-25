test_that("crant_xyz2id works", {
  skip_if_offline()
  skip_if_not(crant_token_available(),
              message="Unable to obtain a crant access token")
  skip_if_not(crant_scene_available(),
              message="Unable to build CRANT neuroglancer scene")
  # root_id changes with proofreading edits, so just check we get a valid ID
  rid <- crant_xyz2id(cbind(37306, 31317, 1405), rawcoords=TRUE)
  expect_type(rid, "character")
  expect_true(nchar(rid) >= 15)

  # supervoxel_id is stable
  expect_equal(
    crant_xyz2id(cbind(37306, 31317, 1405), rawcoords=TRUE, root=F),
    "74452055821276049")
})

test_that("crant_islatest works", {
  skip_if_offline()
  skip_if_not(crant_token_available(),
              message="Unable to obtain a crant access token")
  skip_if_not(crant_scene_available(),
              message="Unable to build CRANT neuroglancer scene")
  expect_false(crant_islatest("576460752684030043"))
  expect_false(isTRUE(all.equal(
    crant_latestid("576460752684030043"), "576460752684030043")))
})

test_that("crant_ids works", {
  expect_equal(crant_ids("576460752684030043"), "576460752684030043")
  expect_equal(crant_ids("576460752684030043", integer64 = T), bit64::as.integer64("576460752684030043"))

  df1=data.frame(pt_root_id=bit64::as.integer64("576460752684030043"))
  df2=data.frame(id=bit64::as.integer64("576460752684030043"))

  expect_equal(crant_ids(df1, integer64 = F), "576460752684030043")
  expect_equal(crant_ids(df1), df1$pt_root_id)
  expect_equal(crant_ids(df2, integer64 = F), "576460752684030043")
})

test_that("crant_updateids writes supervoxel-derived roots into original rows", {
  testthat::local_mocked_bindings(
    crant_islatest = function(x, ...) rep(FALSE, length(x)),
    crant_rootid = function(x, ...) {
      if (is.na(x)) NA_character_ else paste0("root-", x)
    },
    crant_latestid = function(rootid, ...) paste0("latest-", rootid),
    .package = "crantr"
  )

  input <- data.frame(
    root_id = c("100", "200", "300"),
    supervoxel_id = c("sv1", NA, "sv3")
  )
  result <- crant_updateids(input)

  expect_equal(result$root_id, c("root-sv1", "latest-200", "root-sv3"))
})

test_that("crant_updateids persists IDs resolved from positions", {
  testthat::local_mocked_bindings(
    crant_islatest = function(x, ...) rep(FALSE, length(x)),
    crant_xyz2id = function(x, rawcoords, root, ...) {
      if (root) paste0("root-at-", x) else paste0("sv-at-", x)
    },
    crant_rootid = function(x, ...) {
      if (is.na(x)) NA_character_ else paste0("root-for-", x)
    },
    crant_latestid = function(rootid, ...) paste0("latest-", rootid),
    .package = "crantr"
  )

  input <- data.frame(root_id = "100", supervoxel_id = NA_character_,
                      position = I(list("1,2,3")))
  result <- crant_updateids(input)

  expect_equal(result$supervoxel_id, "sv-at-1,2,3")
  expect_equal(result$root_id, "root-for-sv-at-1,2,3")
})

test_that("quiet_function returns the wrapped function value", {
  expect_equal(quiet_function(function() {
    cat("noisy output")
    message("noisy message")
    "resolved-id"
  }), "resolved-id")
})

test_that("crant_updateids writes direct vector updates into original elements", {
  testthat::local_mocked_bindings(
    crant_islatest = function(x, ...) c(TRUE, FALSE, FALSE),
    crant_latestid = function(rootid, ...) c("new-2", NA_character_),
    .package = "crantr"
  )

  expect_warning(
    result <- crant_updateids(c("1", "2", "3")),
    "failed to update: 1"
  )
  expect_equal(result, c("1", "new-2", "3"))
})

test_that("crant_cellid_from_segid", {
  skip("Skipping crant_cellid_from_segid as crant doesn't yet have a proper cell_id table")
  rid=crant_latestid("576460752684030043")
  expect_equal(crant_cellid_from_segid(rid),12967L)
})
