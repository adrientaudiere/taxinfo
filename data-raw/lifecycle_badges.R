# Lifecycle badges of the documented topics.
#
# Rscript data-raw/lifecycle_badges.R inventory
#   writes data-raw/lifecycle_badges.csv: one row per public Rd topic, with its
#   functions, source file and current badge.
# Rscript data-raw/lifecycle_badges.R apply
#   sets in R/*.R the badge given in the `badge` column of the csv, then
#   regenerate the documentation with devtools::document().
#
# The badge lives in @description (never in the title), as the two lines:
#   <a href=".../Rules.html#lifecycle">
#   <img src=".../badge/lifecycle-<status>-<colour>" alt="lifecycle-<status>"></a>

colours <- c(
  experimental = "orange",
  maturing = "blue",
  stable = "green",
  deprecated = "orange",
  superseded = "blue"
)
csv <- "data-raw/lifecycle_badges.csv"
img_re <- "badge/lifecycle-[a-z]+-[a-z]+\" alt=\"lifecycle-[a-z]+\""

topic_of <- function(block) {
  rd <- roxygen2::block_get_tag_value(block, "rdname")
  nm <- roxygen2::block_get_tag_value(block, "name")
  cl <- block$call
  # parse_package(env = NULL) leaves block$object empty: take the assigned name
  obj <- if (is.call(cl) && as.character(cl[[1]]) %in% c("<-", "=")) {
    as.character(cl[[2]])
  }
  rd %||% nm %||% obj %||% NA_character_
}

badge_blocks <- function() {
  blocks <- roxygen2::parse_package(".", env = NULL)
  rows <- lapply(blocks, function(b) {
    internal <- roxygen2::block_has_tags(b, "noRd") ||
      identical(roxygen2::block_get_tag_value(b, "keywords"), "internal")
    lines <- vapply(b$tags, \(t) as.integer(t$line), integer(1))
    data.frame(
      topic = topic_of(b),
      file = b$file,
      from = min(lines),
      to = as.integer(b$line) - 1L,
      internal = internal
    )
  })
  do.call(rbind, rows)
}

img_line <- function(src, from, to) {
  i <- from - 1L + grep(img_re, src[from:to])
  if (length(i) > 1) {
    stop("several badges in one block (lines ", toString(i), ")")
  }
  i
}

inventory <- function() {
  b <- badge_blocks()
  b <- b[!b$internal & !is.na(b$topic) & b$topic != "taxinfo-package", ]
  b <- b[file.exists(file.path("man", paste0(b$topic, ".Rd"))), ]
  b$badge <- vapply(
    seq_len(nrow(b)),
    function(k) {
      src <- readLines(b$file[k])
      i <- img_line(src, b$from[k], b$to[k])
      if (length(i) == 0) {
        ""
      } else {
        sub('.*alt="lifecycle-([a-z]+)".*', "\\1", src[i])
      }
    },
    character(1)
  )
  b$functions <- vapply(
    b$topic,
    function(tp) {
      rd <- readLines(file.path("man", paste0(tp, ".Rd")))
      toString(sub(
        "^\\\\alias\\{(.*)\\}$",
        "\\1",
        grep("^\\\\alias\\{", rd, value = TRUE)
      ))
    },
    character(1)
  )
  # a topic built from several blocks (@rdname) keeps the badge of the block that has one
  b <- b[order(b$badge == ""), ]
  b <- b[!duplicated(b$topic), ]
  out <- data.frame(
    topic = b$topic,
    functions = b$functions,
    file = basename(b$file),
    badge = b$badge
  )
  out <- out[order(out$file, out$topic), ]
  write.csv(out, csv, row.names = FALSE)
  message(
    nrow(out),
    " topics written to ",
    csv,
    "; without badge: ",
    sum(out$badge == "")
  )
}

apply_badges <- function() {
  wanted <- read.csv(csv, colClasses = "character")
  bad <- setdiff(wanted$badge, names(colours))
  if (length(bad)) {
    stop("unknown badge: ", toString(bad))
  }
  b <- merge(badge_blocks(), wanted[, c("topic", "badge")], by = "topic")
  b$img <- vapply(
    seq_len(nrow(b)),
    \(k) length(img_line(readLines(b$file[k]), b$from[k], b$to[k])) > 0,
    logical(1)
  )
  none <- setdiff(b$topic, b$topic[b$img])
  if (length(none)) {
    stop("no badge under @description in: ", toString(none), ". Add one first.")
  }
  b <- b[b$img, ]
  for (f in unique(b$file)) {
    src <- readLines(f)
    for (k in which(b$file == f)) {
      i <- img_line(src, b$from[k], b$to[k])
      st <- b$badge[k]
      src[i] <- sub(
        img_re,
        sprintf(
          'badge/lifecycle-%s-%s" alt="lifecycle-%s"',
          st,
          colours[[st]],
          st
        ),
        src[i]
      )
    }
    writeLines(src, f)
  }
  message(nrow(b), " badges set; now run devtools::document()")
}

mode <- commandArgs(trailingOnly = TRUE)[1]
switch(
  mode %||% "",
  inventory = inventory(),
  apply = apply_badges(),
  stop("usage: Rscript data-raw/lifecycle_badges.R inventory|apply")
)
