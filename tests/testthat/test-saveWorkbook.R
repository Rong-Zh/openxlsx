
context("save workbook")

test_that("saveWorkbook only declares drawing parts that it writes", {
  workbook <- createWorkbook()
  addWorksheet(workbook, "Data")
  addWorksheet(workbook, "Image")
  addWorksheet(workbook, "Comment")
  writeData(workbook, "Data", 1)
  writeComment(workbook, "Comment", 1, 1, createComment("A note"))
  worksheetOrder(workbook) <- c(3, 1, 2)

  first <- temp_xlsx()
  saveWorkbook(workbook, first)

  image <- system.file("extdata", "einstein.jpg", package = "openxlsx")
  insertImage(workbook, "Image", image)
  second <- temp_xlsx()
  saveWorkbook(workbook, second)

  directory <- tempfile()
  dir.create(directory)
  for (file in c(first, second)) {
    destination <- file.path(directory, basename(file))
    unzip(file, exdir = destination)
    part <- function(name) paste(readUTF8(file.path(destination, name)), collapse = "")
    with_image <- identical(file, second)
    content_types <- part("[Content_Types].xml")
    data_rels <- part("xl/worksheets/_rels/sheet1.xml.rels")
    image_rels <- part("xl/worksheets/_rels/sheet2.xml.rels")
    comment_rels <- part("xl/worksheets/_rels/sheet3.xml.rels")

    expect_false(grepl("../drawings/", data_rels, fixed = TRUE))
    expect_false(grepl('PartName="/xl/drawings/drawing1.xml"', content_types, fixed = TRUE))
    expect_false(grepl('PartName="/xl/drawings/drawing3.xml"', content_types, fixed = TRUE))
    expect_identical(grepl('Target="../drawings/drawing2.xml"', image_rels, fixed = TRUE), with_image)
    expect_identical(grepl('PartName="/xl/drawings/drawing2.xml"', content_types, fixed = TRUE), with_image)
    expect_identical(file.exists(file.path(destination, "xl/drawings/drawing2.xml")), with_image)
    expect_match(comment_rels, 'Target="../drawings/vmlDrawing3.vml"', fixed = TRUE)
    expect_true(file.exists(file.path(destination, "xl/drawings/vmlDrawing3.vml")))
    expect_identical(getSheetNames(file), c("Comment", "Data", "Image"))
  }
  unlink(c(first, second, directory), recursive = TRUE)
})


test_that("test return values for saveWorkbook", {
  
  tempFile <- temp_xlsx()
  wb<-createWorkbook()
  addWorksheet(wb,"name")
  expect_true( saveWorkbook(wb,tempFile,returnValue = TRUE))
  
  expect_error( saveWorkbook(wb,tempFile,returnValue = TRUE))
  
  
  expect_invisible( saveWorkbook(wb,tempFile,returnValue = FALSE ,overwrite = TRUE))
  unlink(tempFile, recursive = TRUE, force = TRUE)
  
}
)

# regression test for a typo
test_that("regression test for #248", {
  
  # Basic data frame
  df <- data.frame(number = 1:3, percent = 4:6/100)
  tempFile <- temp_xlsx()
  
  # no formatting
  expect_silent(write.xlsx(df, tempFile, borders = "columns", overwrite = TRUE))
  
  # Change column class to percentage
  class(df$percent) <- "percentage"
  expect_silent(write.xlsx(df, tempFile, borders = "columns", overwrite = TRUE))
})


# test for hyperrefs
test_that("creating hyperlinks", {
  
  # prepare a file
  tempFile <- temp_xlsx()
  wb <- createWorkbook()
  sheet <- "test"
  addWorksheet(wb, sheet)
  img <- "D:/somepath/somepicture.png"
  
  # warning: col and row provided, but not required
  expect_warning(
    linkString <- makeHyperlinkString(col = 1, row = 4,
                                      text = "test.png", file = img))
  
  linkString2 <- makeHyperlinkString(text = "test.png", file = img)
  
  # col and row not needed
  expect_equal(linkString, linkString2)
  
  # write file without errors
  writeFormula(wb, sheet, x = linkString, startCol = 1, startRow = 1)
  expect_silent(saveWorkbook(wb, tempFile, overwrite = TRUE))
  
  # TODO: add a check that the written xlsx file contains linkString
  
})
