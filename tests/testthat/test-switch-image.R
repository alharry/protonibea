# Changing image on the Annotate tab must never write the new image's
# measurement or fish details into the previous image's reading.
two_image_ctx <- function() {
  p <- create_project(file.path(tempfile("pn-switch-"), "p"))
  ty <- starter_measurement_types("sectioned")
  write_measurement_types(p, ty)
  measured <- function(img, fish, core, edge) {
    m <- new_measurement(img, fish_id = fish)
    m <- set_scale_length(add_scale_point(add_scale_point(m, 0, 0), 100, 0), 1)
    m <- measure_core(m, core[1], core[2])
    save_measurement(measure_point(m, "ventral_radius", "radius", edge[1], edge[2]),
                     p$measurements)
  }
  ms <- list(a.jpg = measured("a.jpg", "F1", c(100, 400), c(60, 210)),
             b.jpg = measured("b.jpg", "F2", c(110, 398), c(20, 240)),
             c.jpg = measured("c.jpg", "F3", c(300, 100), c(500, 150)))
  links <- data.frame(image = names(ms), fish_id = c("F1", "F2", "F3"), otolith = "left",
                      preparation = "section", stringsAsFactors = FALSE)
  shiny::reactiveValues(
    project = p, metadata = NULL, readers = NULL, links = links, reader = "R1", image = NULL,
    link_focus = NULL, measurement_types = ty, measurements = ms, species = NA_character_,
    images_rev = 0, status_rev = 0, readings_rev = 0
  )
}

test_that("changing image leaves the previous image's reading alone", {
  ctx <- two_image_ctx()
  p <- shiny::isolate(ctx$project)
  shiny::testServer(mod_annotate_server, args = list(ctx = ctx, nav = list(go = function(by) NULL)), {
    go <- function(img) { ctx$image <- img; session$flushReact() }
    saved <- function(img) load_reading(p$readings, img, "R1")
    go("a.jpg")
    r <- reading()
    for (d in c(80, 110, 150, 190)) r <- add_mark_at_distance(r, "R", d)
    commit(r)
    before <- saved("a.jpg")
    expect_equal(before$marks$distance_px, c(80, 110, 150, 190))
    for (img in c("b.jpg", "a.jpg", "c.jpg", "b.jpg", "c.jpg", "a.jpg", "b.jpg", "a.jpg")) {
      go(img)
      expect_equal(reading()$image, img)
      expect_equal(reading()$fish_id, c(a.jpg = "F1", b.jpg = "F2", c.jpg = "F3")[[img]])
      expect_equal(saved("a.jpg"), before)
    }
    expect_equal(reading()$marks$distance_px, c(80, 110, 150, 190))
  })
})
