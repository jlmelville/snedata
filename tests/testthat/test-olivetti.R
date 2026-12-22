test_that("show_olivetti_face rejects invalid face and pose indices", {
  expect_error(
    show_olivetti_face(data.frame(), face = 41, pose = 1),
    "face must be an integer between 1 and 40"
  )
  expect_error(
    show_olivetti_face(data.frame(), face = 1, pose = 1.5),
    "pose must be an integer between 1 and 10"
  )
})

test_that("face loaders do not attach RnavGraphImageData", {
  skip_if_not_installed("RnavGraphImageData")
  skip_if(
    "package:RnavGraphImageData" %in% search(),
    "RnavGraphImageData is already attached"
  )

  frey <- frey_faces()
  olivetti <- olivetti_faces()

  expect_equal(dim(frey), c(1965L, 561L))
  expect_equal(dim(olivetti), c(400L, 4097L))
  expect_identical(names(frey)[c(1, 560, 561)], c("px1", "px560", "color"))
  expect_identical(
    names(olivetti)[c(1, 4096, 4097)],
    c("px1", "px4096", "Label")
  )
  rows <- c(1, 10, 11, 400)
  expect_identical(rownames(olivetti)[rows], c("1_1", "1_10", "2_1", "40_10"))
  expect_identical(as.character(olivetti$Label[rows]), c("1", "1", "2", "40"))
  expect_identical(levels(olivetti$Label), as.character(1:40))
  expect_false("package:RnavGraphImageData" %in% search())
})
