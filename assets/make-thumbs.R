# Make lightweight copies of images so pages load quickly.
#
# Runs automatically before every `quarto render` (see `pre-render` in
# _quarto.yml) and only does work for images that are new or have changed.
#
# 1. Photos: any `images/web/<path>.webp` referenced in a top-level .qmd file
#    or in competition/<year>/*.qmd is made from the original photo at
#    images/<path>.(jpg|jpeg|png), shrunk to at most 1600px on the long edge.
#    To add a new photo, put the original in images/<year>/ and reference
#    images/web/<year>/<name>.webp instead.
#
# 2. Listing thumbnails, shrunk to fit 720 x 480, from the `image:` field of:
#    - each entry, competition/<year>/<entry>/index.qmd
#        -> assets/thumbs/<year>/<entry>.webp (used by assets/entry-grid.ejs)
#    - each year page, competition/<year>/index.qmd
#        -> assets/thumbs/<year>.webp (used by assets/year-list.ejs)
#    The entry folders are only read, never changed. The listing templates
#    fall back to the original image if a thumbnail is missing.

if (!requireNamespace("magick", quietly = TRUE)) {
  message("make-thumbs: the 'magick' package is not installed; skipping. ",
          "Pages will use the full-size images instead.")
  quit(status = 0)
}

needs_update <- function(src, dest) {
  !file.exists(dest) || file.mtime(src) > file.mtime(dest)
}

shrink <- function(src, dest, geometry, quality) {
  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  # Read only the first frame: decoding every frame of a large animated GIF
  # can take gigabytes of memory.
  img <- magick::image_read(paste0(src, "[0]"))
  img <- magick::image_orient(img) # respect camera rotation
  img <- magick::image_strip(img) # drop EXIF and other metadata
  img <- magick::image_resize(img, geometry)
  magick::image_write(img, dest, format = "webp", quality = quality)
  message(sprintf("make-thumbs: %s -> %s (%s)", src, dest,
                  format(structure(file.size(dest), class = "object_size"),
                         units = "auto")))
}

# 1. Web copies of photos ----------------------------------------------------
pages <- Sys.glob(c("*.qmd", "competition/*/*.qmd"))
refs <- unlist(lapply(pages, function(p) {
  lines <- readLines(p, warn = FALSE)
  regmatches(lines, gregexpr("images/web/[^)\"'{}]+?\\.webp", lines))
}))
for (dest in unique(refs)) {
  stem <- sub("^images/web/(.*)\\.webp$", "images/\\1", dest)
  candidates <- paste0(stem, c(".jpg", ".JPG", ".jpeg", ".JPEG", ".png", ".PNG"))
  src <- candidates[file.exists(candidates)][1]
  if (is.na(src)) {
    message("make-thumbs: no original found for ", dest)
    next
  }
  if (needs_update(src, dest)) shrink(src, dest, "1600x1600>", quality = 72)
}

# 2. Listing thumbnails ------------------------------------------------------
for (qmd in Sys.glob(c("competition/*/index.qmd", "competition/*/*/index.qmd"))) {
  image <- rmarkdown::yaml_front_matter(qmd)$image
  if (is.null(image)) next
  src <- file.path(dirname(qmd), image)
  if (!file.exists(src)) next
  parts <- strsplit(dirname(qmd), "/", fixed = TRUE)[[1]]
  dest <- if (length(parts) == 2) {
    file.path("assets", "thumbs", paste0(parts[2], ".webp"))
  } else {
    file.path("assets", "thumbs", parts[2], paste0(parts[3], ".webp"))
  }
  if (needs_update(src, dest)) shrink(src, dest, "720x480>", quality = 80)
}
