# Match entire fields including their terminators. Gaps would otherwise
# allow a regex search to silently skip a malformed quote.
csv_fields <- function(path) {
  bytes <- readBin(path, "raw", n = file.size(path))
  text <- rawToChar(bytes)
  require_true(length(bytes) == nchar(text, type = "bytes") && validUTF8(text))
  Encoding(text) <- "UTF-8"
  text <- sub("^\ufeff", "", text)
  require_true(nzchar(text))
  if (!grepl("[\r\n]$", text)) text <- paste0(text, "\n")
  pattern <- '(?:"(?:[^"]++|"")*+"|[^",\r\n]*+)(?:,|\r\n?|\n)'
  matches <- gregexpr(pattern, text, perl = TRUE)
  require_true(sum(attr(matches[[1L]], "match.length")) == nchar(text))
  tokens <- regmatches(text, matches)[[1L]]
  ends <- which(!endsWith(tokens, ","))
  width <- ends[[1L]]
  require_true(all(diff(c(0L, ends)) == width))
  fields <- sub("(,|\r\n?|\n)$", "", tokens, perl = TRUE)
  quoted <- startsWith(fields, '"')
  fields[quoted] <- gsub('""', '"', sub('^"(.*)"$', '\\1',
    fields[quoted]), fixed = TRUE)
  header <- fields[seq_len(width)]
  require_true(strings(header))
  list(header = header, values = fields[-seq_len(width)])
}

typed_field <- function(x, type) {
  if (type == "character") return(x)
  present <- !is.na(x)
  if (type == "logical") {
    require_true(all(x[present] %in% c("TRUE", "FALSE")))
    return(as.logical(x))
  }
  if (type == "integer") {
    require_true(all(grepl("^[+-]?[0-9]+$", x[present])))
    result <- as.integer(x)
    require_true(!anyNA(result[present]))
    return(result)
  }
  decimal <- "^[+-]?([0-9]+([.][0-9]*)?|[.][0-9]+)([Ee][+-]?[0-9]+)?$"
  require_true(all(grepl(decimal, x[present])))
  result <- as.double(x)
  require_true(all(is.finite(result[present])))
  # Large integer tokens may round to another integer in a double.
  large <- present & abs(result) >= 2^53 & grepl("^[+-]?[0-9]+$", x)
  if (any(large)) {
    digits <- sub("^[+-]?0*", "", x[large])
    require_true(all(sprintf("%.0f", abs(result[large])) == digits))
  }
  zero <- present & result == 0
  require_true(!any(grepl("[1-9]", sub("[Ee].*$", "", x[zero]))))
  result
}

read_table <- function(path, reader) {
  parsed <- csv_fields(path)
  width <- length(parsed$header)
  n <- length(parsed$values) / width
  columns <- reader$columns
  values <- lapply(seq_len(width), function(i) {
    name <- parsed$header[[i]]
    type <- if (name %in% names(columns)) columns[[name]] else "character"
    x <- parsed$values[i + (seq_len(n) - 1L) * width]
    x[x %in% reader$na] <- NA_character_
    typed_field(x, type)
  })
  names(values) <- parsed$header
  list(
    data = list2DF(values),
    missing = setdiff(names(columns), parsed$header)
  )
}

read_artifact <- function(path, reader, expected) {
  before <- file_hash(path)
  if (!identical(before, expected)) return(list(error = "artifact_changed"))
  if (is.na(before)) return(list(error = "unreadable_artifact"))
  result <- tryCatch(
    withCallingHandlers(read_table(path, reader), warning = function(w) stop("parse")),
    error = function(e) list(error = "parse_failure")
  )
  if (!identical(before, file_hash(path))) return(list(error = "artifact_changed"))
  result
}

# Cache entries are shared only across identical reader and content pairs.
# Reference counts cover each alias, including repeated paths.
table_cache <- function(specs, root, manifest) {
  root <- root_path(root)
  entries <- new.env(parent = emptyenv())
  readers <- list()
  bindings <- lapply(specs, function(spec) {
    records <- manifest[[spec$id]]$artifacts
    aliases <- vapply(records, `[[`, "", "alias")
    bindings <- lapply(aliases, function(alias) {
      a <- spec$artifacts[[alias]]
      path <- resolve_path(root, a$path)
      hash <- records[[match(alias, aliases)]]$md5
      if (is.null(hash)) hash <- NA_character_
      # Intern reader configurations directly so long column lists do not
      # exceed R's symbol length limit or depend on JSON name encoding.
      config <- which(vapply(readers, identical, logical(1), a$reader))
      if (!length(config)) {
        config <- length(readers) + 1L
        readers[[config]] <<- a$reader
      }
      key <- paste(hash, config)
      entry <- entries[[key]]
      if (is.null(entry)) entry <- list(count = 0L)
      entry$count <- entry$count + 1L
      entries[[key]] <- entry
      list(key = key, path = path, hash = hash, reader = a$reader)
    })
    names(bindings) <- aliases
    bindings
  })
  function(id) {
    lapply(bindings[[id]], function(b) {
      entry <- entries[[b$key]]
      if (is.null(entry$value)) {
        entry$value <- read_artifact(b$path, b$reader, b$hash)
      }
      entry$count <- entry$count - 1L
      if (entry$count == 0L) {
        rm(list = b$key, envir = entries)
      } else {
        entries[[b$key]] <- entry
      }
      if (!identical(b$hash, file_hash(b$path))) return(list(error = "artifact_changed"))
      entry$value
    })
  }
}
