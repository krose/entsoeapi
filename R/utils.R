globalVariables(
  names = c(
    "doc_status",
    "TimeSeries.mRID",
    "ts_point_position",
    "ts_resolution",
    "eic_code",
    "eic_long_name",
    "eic_name"
  )
)


#' @title
#' instantiate a memory cache store for maximum 1 hour
#'
#' @param max_age Maximum age of files in cache before they are evicted,
#'                in seconds. Use Inf for no age limit.
#'
#' @importFrom cachem cache_mem
#'
#' @noRd
m <- cache_mem(max_age = .max_age)


#' @title
#' Disk caches opened in this session, keyed by directory
#'
#' @noRd
disk_caches <- new.env(parent = emptyenv())


#' @title
#' Results of there_is_provider() probes in this session, keyed by probe URL
#'
#' @noRd
provider_cache <- new.env(parent = emptyenv())


#' @title
#' Select the cache used for downloaded reference tables
#'
#' @description
#' By default the in-memory cache `m` is used, so EIC tables are downloaded
#' again in every new R session. Setting
#' `options(entsoeapi.cache_dir = tools::R_user_dir("entsoeapi", "cache"))`
#' (or any other directory) switches to a persistent disk cache whose
#' entries expire after `getOption("entsoeapi.cache_max_age", 86400)`
#' seconds.
#'
#' @return A cachem cache object.
#'
#' @importFrom cachem cache_disk
#' @importFrom checkmate assert_string assert_number
#'
#' @noRd
eic_cache <- function() {
  cache_dir <- getOption("entsoeapi.cache_dir")
  if (is.null(cache_dir)) return(m)
  assert_string(
    x = cache_dir,
    min.chars = 1L,
    .var.name = "entsoeapi.cache_dir"
  )
  max_age <- getOption("entsoeapi.cache_max_age", 86400)
  assert_number(x = max_age, lower = 0, .var.name = "entsoeapi.cache_max_age")

  key <- paste(normalizePath(path = cache_dir, mustWork = FALSE), max_age)
  if (is.null(disk_caches[[key]])) {
    disk_caches[[key]] <- cache_disk(dir = cache_dir, max_age = max_age)
  }
  disk_caches[[key]]
}


#' @title
#' Extract a deeply nested element from a list by a sequence of keys
#'
#' @param .x A list or environment to index into.
#' @param ... A sequence of integer positions or character names specifying the
#'   path to the desired element. Traversal stops and returns `NULL` as soon as
#'   any intermediate node is `NULL`.
#'
#' @return The element at the end of the key path, or `NULL` if any step
#'   along the path evaluates to `NULL`.
#'
#' @noRd
pluck <- function(.x, ...) {
  if (!is.null(.x)) {
    for (key in list(...)) {
      .x <- .x[[key]]
    }
  }
  .x
}


#' @title
#' Wrap a function to capture errors instead of throwing
#'
#' @param .f A function to wrap.
#'
#' @return A new function with the similar (simplified) arguments as `.f`.
#'   When called, it always returns a named list with two elements: `result`
#'   (the return value of `.f`, or `otherwise` on error) and `error` (the
#'   condition object, or `NULL` on success).
#'
#' @noRd
safely <- function(.f) {
  function(...) {
    tryCatch(
      expr = list(result = .f(...), error = NULL),
      error = \(e) list(result = NULL, error = e)
    )
  }
}


#' @title
#' set tibble class without importing tibble
#'
#' @param df the input data.frame
#'
#' @return A [tibble::tibble()].
#'
#' @noRd
as_tbl <- function(df) {
  if (!is.data.frame(df)) df <- as.data.frame(x = df, stringsAsFactors = FALSE)
  class(df) <- c("tbl_df", "tbl", "data.frame")
  df
}


#' @title
#' Retrieve a cached value or compute, cache, and return it
#'
#' @param key Character scalar. The cache key.
#' @param compute_fn A zero-argument function that produces the value.
#' @param label Character scalar. A human-readable label for CLI messages.
#' @param loud if TRUE emits CLI messages. Defaults to TRUE.
#'
#' @return The cached or freshly computed value associated with `key`.
#'   A `NULL` value (a failed download) is returned but not cached, so the
#'   next call tries again instead of reusing the failure. An expired entry
#'   counts as missing and is computed again.
#'
#' @importFrom cachem is.key_missing
#' @importFrom cli cli_alert_info cli_h1
#'
#' @noRd
cache_get_or_compute <- function(key, compute_fn, label, loud = TRUE) {
  if (loud) cli_h1("public download")
  cache <- eic_cache()
  # do not ask cache$exists() first: the disk cache reports an expired entry as
  # existing, then get() drops it and returns a 'key_missing' object
  val <- cache$get(key = key)
  if (is.key_missing(val)) {
    if (loud) cli_alert_info("downloading {label} ...")
    val <- compute_fn()
    if (!is.null(val)) cache$set(key = key, value = val)
  } else if (loud) {
    cli_alert_info("pulling {label} from cache")
  }
  val
}


#' @title
#' Assert that an EIC code is syntactically valid
#'
#' @description
#' Throws an informative error if `eic` is not a syntactically valid
#' Energy Identification Code (EIC). Validity requires all three conditions
#' to hold: the string must be exactly 16 characters long, the first 15
#' characters must belong to the EIC alphabet (`[A-Z0-9-]`), and the 16th
#' character must match the check character computed by the ENTSO-E
#' weighted-modulo-37 algorithm. Called for its side-effect; returns
#' invisibly on success.
#'
#' @param eic A length-one character string to assert.
#' @param var_name `[character(1)]` Name used for `eic` in error messages.
#'   Passed through to `checkmate` assertion functions.
#' @param null_ok `[logical(1)]` If `TRUE`, `NULL` is accepted without error.
#'
#' @return Invisibly returns `eic`. Called for its side-effect (assertion).
#'
#' @importFrom checkmate assert_string
#' @importFrom stringr str_sub str_split_1
#' @importFrom cli cli_abort
#'
#' @noRd
assert_eic <- function(eic, var_name = "eic", null_ok = FALSE) {
  if (is.null(eic) && isTRUE(null_ok)) return(invisible(eic))

  assert_string(
    x = eic,
    n.chars = 16L,
    pattern = "^[A-Z0-9-]*$",
    .var.name = var_name
  )

  eic_char_vector <- str_sub(string = eic, start = 1L, end = 15L) |>
    str_split_1(pattern = "")
  vals <- possible_eic_chars[eic_char_vector]
  total_sum <- sum(vals * 16L:2L)

  char_idx  <- (36L - (total_sum - 1L) %% 37L) + 1L
  exp_char <- names(possible_eic_chars)[char_idx]
  checksum_char <- str_sub(string = eic, start = 16L, end = 16L)

  if (checksum_char == exp_char) {
    invisible(eic)
  } else {
    cli_abort(c(
      "Invalid EIC checksum character in {.arg {var_name}}",
      "x" = "Expected {.val {exp_char}}, got {.val {checksum_char}}"
    ))
  }
}


#' @title
#' Validate a security token
#'
#' @description
#' Asserts that `security_token` is a non-empty string that does not contain
#' URL-sensitive characters (`?` or `&`), which would corrupt the query string
#' sent to the ENTSO-E API and generally complies with the UUID v4 format,
#' which is a 32-character hexadecimal string in the format:
#' xxxxxxxx-xxxx-xxxx-xxxx-xxxxxxxxxxxx.
#'
#' @param security_token A character scalar to validate.
#'
#' @return Invisibly returns `security_token`.
#'   Called for its side-effect (assertion).
#'
#' @importFrom checkmate test_string
#' @importFrom cli cli_abort
#'
#' @noRd
check_sec_token <- function(security_token) {
  uuid_v4_pattern <- paste(
    "^[0-9a-fA-F]{8}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}",
    "[0-9a-fA-F]{4}-[0-9a-fA-F]{12}$",
    sep = "-"
  )
  if (!test_string(x = security_token, pattern = uuid_v4_pattern)) {
    cli_abort(
      "The {.arg security_token} should comply with the UUID v4 format!"
    )
  }
  invisible(security_token)
}


#' @title
#' Calculate the Number of Children for a Given Nodeset
#'
#' @description
#' iterate through XML all children of a given XML nodeset,
#' and detect if they have children as well or not
#' and finally count the number of detected children
#'
#' @param nodeset An `xml_node` whose children are inspected.
#'
#' @return An integer scalar: the count of child nodes that themselves have
#'   at least one child.
#'
#' @importFrom xml2 xml_length xml_children
#'
#' @noRd
number_of_children <- function(nodeset) {
  sum(xml_length(xml_children(nodeset)) > 0L)
}


#' @title
#' Extract the Contents of XML nodesets
#'
#' @description
#' extract the content of the provided XML nodesets,
#' and compose a list of tibbles from them.
#' Used by the EIC helper (en_eic()) for flat nodesets.
#'
#' @param nodesets A list of `xml_node` objects to extract data from.
#' @param prefix Character scalar or `NULL`. An optional prefix prepended to
#'   column names in the resulting tibbles.
#'
#' @return A list of tibbles, one per nodeset element.
#'
#' @importFrom xml2 as_list xml_name
#' @importFrom stringr str_c
#' @importFrom cli cli_warn
#'
#' @noRd
extract_nodesets <- function(nodesets, prefix = NULL) {
  nodesets |>
    lapply(
      FUN = \(nodeset) {
        # convert the branches into a named vector
        named_vect <- nodeset |>
          as_list() |>
          unlist(recursive = TRUE)

        # convert the named_vect from NULL to NA if there is no value in it
        if (is.null(named_vect)) named_vect <- NA_character_

        # adjust element names
        names(named_vect) <- str_c(
          prefix,
          xml_name(nodeset),
          names(named_vect),
          sep = "."
        )

        # extract unique vector element names
        unique_names <- names(named_vect) |>
          unique()

        # compose a table from the elements
        vals <- split(x = named_vect, f = names(named_vect))[unique_names]
        max_len <- lengths(vals) |> max()
        non_conformable <- vals[
          lengths(vals) != max_len & max_len %% lengths(vals) != 0L
        ]
        if (length(non_conformable) > 0L) {
          cli_warn(
            "Some XML column lengths are just dividents of the \\
            maximum ({max_len}) column length; recycling with truncation."
          )
        }
        vals |>
          lapply(FUN = \(x) rep_len(x = x, length.out = max_len)) |>
          as_tbl()
      }
    )
}


#' @title
#' Prepend a dot-separated prefix to element names
#'
#' @param prefix Character scalar or `NULL`.
#' @param nms Character vector of element names.
#'
#' @return `nms` unchanged when `prefix` is `NULL`, else `"prefix.nms"`.
#'
#' @noRd
prefixed_names <- function(prefix, nms) {
  if (is.null(prefix)) nms else paste(prefix, nms, sep = ".")
}


#' @title
#' Create a column block
#'
#' @description
#' A block is the columnar intermediate of the XML parser: a named list of
#' equal-length character vectors (`cols`) plus its row count (`n`).
#' Building blocks instead of one named vector per output row keeps the
#' stacking and cross-joining of XML subtrees vectorised.
#'
#' @param cols A named list of equal-length character vectors.
#' @param n Integer scalar. The number of rows.
#'
#' @return A list with elements `n` and `cols`.
#'
#' @noRd
new_block <- function(cols = list(), n = 0L) {
  list(n = n, cols = cols)
}


#' @title
#' Stack column blocks on top of each other
#'
#' @description
#' Same-named XML siblings become additional rows. Columns are united in
#' order of first appearance; a column missing from a block is filled with
#' `NA_character_` for that block's rows.
#'
#' @param blocks A list of blocks as created by new_block().
#'
#' @return A single block.
#'
#' @noRd
stack_blocks <- function(blocks) {
  blocks <- Filter(f = \(b) b$n > 0L, x = blocks)
  if (length(blocks) == 0L) return(new_block())
  if (length(blocks) == 1L) return(blocks[[1L]])

  ns <- vapply(X = blocks, FUN = \(b) b$n, FUN.VALUE = integer(1L))
  all_names <- blocks |>
    lapply(FUN = \(b) names(b$cols)) |>
    unlist(use.names = FALSE) |>
    unique()
  cols <- all_names |>
    lapply(FUN = \(nm) {
      blocks |>
        seq_along() |>
        lapply(FUN = \(k) {
          col <- blocks[[k]]$cols[[nm]]
          if (is.null(col)) rep(x = NA_character_, ns[k]) else col
        }) |>
        unlist(use.names = FALSE)
    })
  names(cols) <- all_names
  new_block(cols = cols, n = sum(ns))
}


#' @title
#' Cross-join two column blocks
#'
#' @description
#' Different-named XML siblings are combined with each other: every row of
#' `a` is paired with every row of `b`, in `a`-major order. Prepending leaf
#' columns to nested rows is the special case of a one-row `a`.
#'
#' @param a,b Blocks as created by new_block().
#'
#' @return A block with `a$n * b$n` rows and the columns of `a` then `b`.
#'
#' @noRd
cross_blocks <- function(a, b) {
  n <- a$n * b$n
  if (n == 0L) return(new_block())
  idx_a <- seq_len(length.out = a$n) |> rep(each = b$n)
  idx_b <- seq_len(length.out = b$n) |> rep.int(times = a$n)
  new_block(
    cols = c(
      lapply(X = a$cols, FUN = \(col) col[idx_a]),
      lapply(X = b$cols, FUN = \(col) col[idx_b])
    ),
    n = n
  )
}


#' @title
#' Convert a column block into a tibble
#'
#' @param block A block as created by new_block().
#'
#' @return A tibble, or an empty tibble for a zero-row block.
#'
#' @noRd
block_to_tbl <- function(block) {
  if (block$n == 0L) return(as_tbl(list()))
  as_tbl(block$cols)
}


#' @title
#' Convert a Group of Flat XML Records into a Column Block
#'
#' @description
#' Fast path of node_to_block() for a group of same-named sibling nodes
#' whose children are all leaves (e.g. the `Point` elements of a `Period`).
#' The fields of all members are fetched with one XPath query from the
#' parent (evaluated inside libxml2, much cheaper than xml_children() over
#' a large nodeset), then scattered into columns by member index.
#'
#' @param parent The `xml_node` holding the members.
#' @param name Character scalar. The (local) element name of the members.
#' @param members An `xml_nodeset` of the `name` children of `parent` that
#'   have element children themselves.
#' @param prefix Character scalar. Column name prefix of the group.
#'
#' @return A block with one row per member, or `NULL` when the group is not
#'   flat or a member repeats a leaf name; the caller then falls back to
#'   the generic recursion.
#'
#' @importFrom xml2 xml_find_all xml_find_first xml_length xml_name xml_text
#'
#' @noRd
flat_records_to_block <- function(parent, name, members, prefix) {
  # local-name() keeps the query independent of the document namespace
  member_path <- sprintf("./*[local-name()='%s']", name)

  # a member with a grandchild of its own is not a flat record;
  # ns = character() skips xml2's default xml_ns() scan of the whole
  # document on every call (the queries need no namespace prefixes)
  deeper <- xml_find_first(
    x = parent,
    xpath = paste0(member_path, "/*/*"),
    ns = character()
  )
  if (!inherits(x = deeper, what = "xml_missing")) return(NULL)

  grandchildren <- xml_find_all(
    x = parent,
    xpath = paste0(member_path, "/*"),
    ns = character()
  )
  member_id <- seq_along(members) |> rep.int(times = xml_length(members))
  if (length(grandchildren) != length(member_id)) return(NULL)
  nms <- xml_name(grandchildren)

  # duplicated leaf names within one record need the generic handling
  if (anyDuplicated(paste(member_id, nms, sep = "\r")) > 0L) return(NULL)

  vals <- xml_text(grandchildren)
  n <- length(members)
  unique_nms <- unique(nms)
  cols <- unique_nms |>
    lapply(FUN = \(nm) {
      hit <- nms == nm
      col <- rep(x = NA_character_, n)
      col[member_id[hit]] <- vals[hit]
      col
    })
  names(cols) <- prefixed_names(prefix = prefix, nms = unique_nms)
  new_block(cols = cols, n = n)
}


#' Separator between the values of several reasons in one cell
#'
#' XML 1.0 does not allow this control character, so it cannot occur in the
#' data. It is replaced with `" | "` once the definitions have been added.
#'
#' @noRd
.reason_sep <- "\x1f"


#' @title
#' Join the rows of a block of reasons into one
#'
#' @description
#' Several `Reason` elements describe their parent together. As separate rows
#' they would be combined with every point of the time series, i.e. each
#' quantity would be repeated once per reason. A missing value becomes `""`,
#' so that the n-th code and the n-th text still belong together.
#'
#' @param block A block, as returned by `new_block()`.
#'
#' @return A one-row block; `block` itself if it has less than two rows.
#'
#' @noRd
join_reasons <- function(block) {
  if (block$n < 2L) return(block)
  cols <- block$cols |>
    lapply(FUN = \(col) {
      col[is.na(col)] <- ""
      paste(col, collapse = .reason_sep)
    })
  new_block(cols = cols, n = 1L)
}


#' @title
#' Recursively Convert an XML Node into a Column Block
#'
#' @description
#' Walks the XML tree depth-first, collecting leaf text values directly
#' via xml_text() / xml_name(). Same-named siblings produce multiple rows
#' (stacked); different-named siblings produce columns (cross-joined).
#' Duplicate leaf names within a single row are collapsed with a "|"
#' separator.
#'
#' @param node An xml_node or length-1 xml_nodeset.
#' @param prefix Character scalar or NULL. Dot-separated path prefix
#'   prepended to all column names produced by this node's subtree.
#'
#' @return A block as created by new_block().
#'
#' @importFrom xml2 xml_children xml_length xml_name xml_text
#'
#' @noRd
node_to_block <- function(node, prefix = NULL) {
  children <- xml_children(node)

  if (length(children) == 0L) {
    # terminal node: its text becomes a single one-row column
    nm <- if (is.null(prefix)) xml_name(node) else prefix
    val <- xml_text(node)
    if (length(val) == 0L || is.na(val)) val <- NA_character_
    cols <- list(val)
    names(cols) <- nm
    return(new_block(cols = cols, n = 1L))
  }

  # classify children as leaf (no grandchildren) vs nested
  # (xml_name/xml_length/xml_text are vectorised over nodesets)
  ch_names <- xml_name(children)
  ch_has_gc <- xml_length(children) > 0L
  leaf_idx <- which(!ch_has_gc)
  nested_idx <- which(ch_has_gc)

  # --- leaf part: a one-row block (or several rows, see below) ---
  leaf_block <- NULL
  if (length(leaf_idx) > 0L) {
    # a leaf has no element children by definition, so its text is its value
    leaf_names <- prefixed_names(prefix = prefix, nms = ch_names[leaf_idx])
    leaf_vals <- xml_text(children[leaf_idx])

    if (anyDuplicated(leaf_names) > 0L) {
      unique_leaf_names <- unique(leaf_names)
      groups <- split(
        x = leaf_vals,
        f = factor(x = leaf_names, levels = unique_leaf_names)
      )
      if (length(nested_idx) == 0L) {
        # no nested siblings: same-named leaves produce multiple rows,
        # shorter groups are padded with NA
        max_len <- lengths(groups) |> max()
        cols <- lapply(X = groups, FUN = \(g) {
          length(g) <- max_len
          unname(g)
        })
        names(cols) <- unique_leaf_names
        return(new_block(cols = cols, n = max_len))
      }
      # nested siblings present: collapse duplicate names with "|"
      leaf_vals <- vapply(
        X = groups,
        FUN = paste,
        FUN.VALUE = character(1L),
        collapse = "|",
        USE.NAMES = FALSE
      )
      leaf_names <- unique_leaf_names
    }
    cols <- as.list(leaf_vals)
    names(cols) <- leaf_names
    leaf_block <- new_block(cols = cols, n = 1L)
  }

  # --- nested part: stack same-named groups, cross-join different ones ---
  nested_block <- new_block()
  if (length(nested_idx) > 0L) {
    nested_names <- ch_names[nested_idx]
    group_blocks <- lapply(X = unique(nested_names), FUN = \(gname) {
      members <- children[nested_idx[nested_names == gname]]
      new_prefix <- paste(c(prefix, gname), collapse = ".")
      # fast path: every member is a flat record of leaves (e.g. Point)
      block <- flat_records_to_block(
        parent = node,
        name = gname,
        members = members,
        prefix = new_prefix
      )
      if (is.null(block)) {
        block <- members |>
          lapply(
            FUN = \(member) node_to_block(node = member, prefix = new_prefix)
          ) |>
          stack_blocks()
      }
      if (gname == "Reason") join_reasons(block) else block
    })
    nested_block <- Reduce(f = cross_blocks, x = group_blocks)
  }

  # --- combine leaf + nested ---
  if (is.null(leaf_block)) return(nested_block)
  if (nested_block$n == 0L) return(leaf_block)
  cross_blocks(a = leaf_block, b = nested_block)
}


#' @title
#' Extract Data From an XML Document into Tabular Format
#'
#' @description
#' Mine data from all levels (leaf, twig, branch)
#' of an XML document and convert them to a tibble.
#' Uses node_to_block() to recursively collect column blocks and
#' block_to_tbl() to construct a single tibble at the end — avoiding
#' per-node tibble creation and per-row vector handling.
#'
#' @param nodesets A list of `xml_node` objects representing the top-level
#'   children of an XML document.
#'
#' @return A tibble combining leaf, twig, and branch data extracted from
#'   `nodesets`.
#'
#' @importFrom xml2 xml_children xml_length xml_name xml_text
#'
#' @noRd
extract_leaf_twig_branch <- function(nodesets) {
  # detect the number of children for each element
  children_of_nodes <- nodesets |>
    vapply(FUN = number_of_children, FUN.VALUE = integer(1L))

  # --- first level: leaf nodesets (no grandchildren) -> one row ---
  leaf_block <- NULL
  if (any(children_of_nodes == 0L)) {
    leaf_ns <- nodesets[children_of_nodes == 0L]

    # expand each leaf nodeset into named character entries;
    # nodes with sub-elements (e.g. timeInterval with start/end)
    # become multiple named entries (one per sub-element)
    leaf_parts <- lapply(X = leaf_ns, FUN = \(ns) {
      nm <- xml_name(ns)
      ch <- xml_children(ns)
      if (length(ch) == 0L) {
        val <- xml_text(ns)
        names(val) <- nm
        val
      } else {
        sub_vals <- xml_text(ch)
        names(sub_vals) <- paste(nm, xml_name(ch), sep = ".")
        sub_vals
      }
    })

    # several reasons: keep the n-th code and the n-th text together
    reason_idx <- which(xml_name(leaf_ns) == "Reason")
    if (length(reason_idx) > 1L) {
      reasons <- reason_idx |>
        lapply(
          FUN = \(i) node_to_block(node = leaf_ns[[i]], prefix = "Reason")
        ) |>
        stack_blocks() |>
        join_reasons()
      leaf_parts[[reason_idx[[1L]]]] <- unlist(reasons$cols)
      leaf_parts[reason_idx[-1L]] <- list(NULL)
    }
    leaf_vec <- unlist(leaf_parts, use.names = TRUE)

    # handle duplicate names by collapsing with "|"
    leaf_names <- names(leaf_vec)
    if (anyDuplicated(leaf_names) > 0L) {
      unique_names <- unique(leaf_names)
      leaf_vec <- vapply(
        X = split(
          x = unname(leaf_vec),
          f = factor(leaf_names, levels = unique_names)
        ),
        FUN = paste,
        FUN.VALUE = character(1L),
        collapse = "|",
        USE.NAMES = FALSE
      )
      leaf_names <- unique_names
    }
    if (length(leaf_vec) > 0L) {
      cols <- as.list(unname(leaf_vec))
      names(cols) <- leaf_names
      leaf_block <- new_block(cols = cols, n = 1L)
    }
  }

  # --- second level: nested nodesets (have grandchildren) ---
  # same-named nested nodesets stack; different-named cross-join
  nested_block <- new_block()
  if (any(children_of_nodes > 0L)) {
    nested_ns <- nodesets[children_of_nodes > 0L]
    nested_names <- xml_name(nested_ns)
    nested_blocks <- lapply(
      X = seq_along(nested_ns),
      FUN = \(i) node_to_block(node = nested_ns[[i]], prefix = nested_names[i])
    )
    group_blocks <- lapply(
      X = unique(nested_names),
      FUN = \(gname) stack_blocks(blocks = nested_blocks[nested_names == gname])
    )
    nested_block <- Reduce(f = cross_blocks, x = group_blocks)
  }

  # --- combine leaf + nested into final tibble ---
  if (is.null(leaf_block)) return(block_to_tbl(nested_block))
  if (nested_block$n == 0L) return(block_to_tbl(leaf_block))
  block_to_tbl(cross_blocks(a = leaf_block, b = nested_block))
}


#' @title
#' Nest columns into a list-column of tibbles
#'
#' @description
#' Equivalent of `tidyr::nest(tbl, {key} = all_of(cols))`: rows are grouped
#' by all the other columns (in order of first appearance) and the `cols`
#' of each group become one tibble in the `key` list-column.
#'
#' @param tbl A tibble.
#' @param cols Character vector. The columns to nest.
#' @param key Character scalar. Name of the new list-column.
#'
#' @return A tibble with one row per distinct combination of the other
#'   columns, followed by the `key` list-column.
#'
#' @importFrom vctrs vec_group_loc vec_slice
#'
#' @noRd
nest_cols <- function(tbl, cols, key) {
  outer <- base::setdiff(x = names(tbl), y = cols)
  groups <- vec_group_loc(tbl[outer])
  inner <- tbl[cols]
  out <- groups$key
  out[[key]] <- groups$loc |> lapply(FUN = \(loc) vec_slice(inner, loc))
  as_tbl(out)
}


#' @title
#' Unite columns into one, pasting the non-missing values
#'
#' @description
#' Equivalent of `tidyr::unite(tbl, col, all_of(cols), sep = sep,
#' remove = TRUE, na.rm = TRUE)`: the new column takes the position of the
#' first united column; rows where every value is missing become `""`.
#'
#' @param tbl A tibble.
#' @param col Character scalar. Name of the new column.
#' @param cols Character vector. The columns to unite (and remove).
#' @param sep Character scalar. Separator between the values.
#'
#' @return The tibble with `cols` replaced by `col`.
#'
#' @noRd
unite_cols <- function(tbl, col, cols, sep = " - ") {
  vals <- lapply(X = tbl[cols], FUN = as.character)
  united <- vapply(
    X = seq_len(nrow(tbl)),
    FUN = \(i) {
      row <- vapply(X = vals, FUN = \(v) v[[i]], FUN.VALUE = character(1L))
      paste(row[!is.na(row)], collapse = sep)
    },
    FUN.VALUE = character(1L)
  )
  first_pos <- min(match(x = cols, table = names(tbl)))
  keep <- base::setdiff(x = names(tbl), y = cols)
  tbl <- tbl[keep]
  tbl[[col]] <- united
  tbl[append(x = keep, values = col, after = first_pos - 1L)]
}


#' @title
#' Calculate the Start Timestamps of Time Series Points
#'
#' @description
#' Fixed-length resolutions (PT4S ... PT60M) are stepped in seconds. The
#' calendar resolutions (P1D, P7D, P1M, P3M, P1Y) are stepped in the local
#' time zone of the period, so that every point starts at local midnight
#' even across DST changes and months of different lengths. The local zone
#' is not sent by the API, so it is inferred from the period boundaries:
#' the first candidate zone in which both of them fall on local midnight.
#'
#' @param start A single POSIXct, the start of the period.
#' @param end A single POSIXct, the end of the period.
#' @param resolution A single ENTSO-E resolution code, e.g. `"P1M"`.
#' @param position An integer vector of 1-based point positions.
#'
#' @return A POSIXct vector in UTC, one element per `position`.
#'
#' @importFrom lubridate period with_tz %m+%
#' @importFrom stats setNames
#' @importFrom cli cli_abort
#'
#' @noRd
ts_point_starts <- function(start, end, resolution, position) {
  fixed_secs <- c(
    PT4S = 4, PT1M = 60, PT15M = 900, PT30M = 1800, PT60M = 3600
  )
  calendar_steps <- list(
    P1D = c(1, "day"), P7D = c(7, "day"), P1M = c(1, "month"),
    P3M = c(3, "month"), P1Y = c(1, "year")
  )

  if (resolution %in% names(fixed_secs)) {
    return(
      as.POSIXct(x = start, tz = "UTC") +
        (position - 1L) * fixed_secs[[resolution]]
    )
  }
  if (!resolution %in% names(calendar_steps)) {
    cli_abort("The resolution is not supported, but {resolution}!")
  }

  # period(num = <vector>, units = "month") would sum the vector into one
  # period; the named-argument form, e.g. period(month = 0:2), is vectorised
  step <- calendar_steps[[resolution]]
  offsets <- do.call(
    what = period,
    args = setNames(
      object = list(as.numeric(step[[1L]]) * (position - 1L)),
      nm = step[[2L]]
    )
  )
  local_start <- with_tz(time = start, tzone = period_tz(start, end))
  with_tz(time = local_start %m+% offsets, tzone = "UTC")
}


#' @title
#' Infer the Local Time Zone of a Period
#'
#' @description
#' ENTSO-E periods of daily or longer resolution begin and end at local
#' midnight of the market area. The first candidate zone in which both
#' boundaries are local midnight wins; failing that, the first one in which
#' the start is; failing that, UTC.
#'
#' @param start A single POSIXct, the start of the period.
#' @param end A single POSIXct, the end of the period.
#'
#' @return A time zone name.
#'
#' @noRd
period_tz <- function(start, end) {
  candidates <- c(
    "Europe/Brussels", "Europe/Helsinki", "Europe/London", "Europe/Istanbul"
  )
  is_midnight <- function(x, tz) {
    lt <- as.POSIXlt(x = x, tz = tz)
    isTRUE(lt$hour == 0L && lt$min == 0L)
  }
  for (tz in candidates) {
    if (is_midnight(start, tz) && is_midnight(end, tz)) return(tz)
  }
  for (tz in candidates) {
    if (is_midnight(start, tz)) return(tz)
  }
  "UTC"
}


#' @title
#' Count the Points a Period Should Have
#'
#' @param start A single POSIXct, the start of the period.
#' @param end A single POSIXct, the end of the period.
#' @param resolution A single ENTSO-E resolution code, e.g. `"P1M"`.
#'
#' @return An integer, the number of point starts in `[start, end)`.
#'
#' @noRd
ts_point_count <- function(start, end, resolution) {
  # the length of the first step bounds the count for fixed resolutions;
  # for the calendar ones a 23-hour DST day is the shortest possible step
  first_step <- diff(
    ts_point_starts(
      start = start, end = end, resolution = resolution, position = 1:2
    )
  )
  min_secs <- min(as.numeric(first_step, units = "secs"), 23 * 3600)
  upper <- ceiling(as.numeric(difftime(end, start, units = "secs")) / min_secs)
  starts <- ts_point_starts(
    start = start, end = end, resolution = resolution,
    position = seq_len(upper + 1L)
  )
  sum(starts < end)
}


#' @title
#' Converts Extracted Data into a Tidy or a Nested format
#'
#' @description
#' In tidy format each record has a calculated 'ts_point_dt_start' timestamp.
#' In nested format each submitted time unit record contains a nested table
#' with detailed data series
#'
#' @param tbl A tibble produced by `xml_to_table()` containing time-series
#'   columns (e.g. `ts_point_position`, `ts_resolution`).
#' @param tidy_output Logical. If `TRUE`, the result is returned in a flat,
#'   tidy format with a calculated `ts_point_dt_start` column. If `FALSE`
#'   (the default), time-series point columns are nested into a list-column.
#'
#' @return A tibble in either tidy (flat) or nested format.
#'
#' @importFrom stringr str_detect str_replace_all str_subset str_match_all
#' @importFrom stringr str_replace
#' @importFrom dplyr mutate all_of n_distinct
#' @importFrom dplyr left_join arrange reframe
#' @importFrom cli cli_abort
#'
#' @noRd
tidy_or_not <- function(tbl, tidy_output = FALSE) {
  # detect which columns have 'bid_ts_' prefix and build a rename map
  original_names <- names(tbl)
  bid_ts_mask <- str_detect(
    string = original_names,
    pattern = "^bid_ts_"
  )
  have_bid_ts_col <- any(bid_ts_mask)

  # convert the original 'bid_ts_' column names to 'ts_'
  if (have_bid_ts_col) {
    names(tbl) <- names(tbl) |>
      str_replace_all(
        pattern = "^bid_ts_",
        replacement = "ts_"
      )
  }

  # extract the ts_point_ column names
  ts_point_cols <- str_subset(
    string = names(tbl),
    pattern = "^ts_point_"
  )

  # extract the ts_reason_ column names
  ts_reason_cols <- str_subset(
    string = names(tbl),
    pattern = "^ts_reason_"
  )

  # if there is no ts_point_ column
  if (length(ts_point_cols) == 0L) {
    # convert the original 'bid_ts_' column names back
    if (have_bid_ts_col) {
      # the tbl may have gained/lost columns
      # match by the renamed (ts_) form
      names(tbl)[bid_ts_mask] <- original_names[bid_ts_mask]
    }
    return(tbl)
  }

  # extract curve type from tbl
  curve_type <- subset(
    x = tbl,
    select = str_match_all(
      string = names(tbl),
      pattern = ".*curve_type$"
    ) |>
      unlist()
  ) |>
    unlist() |>
    unique()

  # select the group by columns
  group_cols <- base::setdiff(
    x = names(tbl),
    y = c(ts_point_cols, ts_reason_cols)
  )

  # if curve_type is 'A01' or absent, do nothing; otherwise branch by type
  if (length(curve_type) == 0L || identical(x = curve_type, y = "A01")) {
    # no adjustment needed
  } else if (identical(curve_type, "A03")) {
    ts_resolution_requ_length <- ts_resolution_real_length <- NULL
    ts_resolution_ok <- ts_time_interval_start <- ts_time_interval_end <- NULL
    ts_source_position <- NULL

    # the columns identifying one period of one time series in the document
    period_cols <- base::intersect(
      x = c(
        "ts_mrid", "ts_resolution",
        "ts_time_interval_start", "ts_time_interval_end"
      ),
      y = names(tbl)
    )

    # calculate 'ts_resolution_requ_length', 'ts_resolution_real_length'
    # and 'ts_resolution_ok' values; a point can have several rows (e.g. the
    # scarcity and the incentive component of an imbalance price), so the
    # distinct positions are counted, not the rows
    tbl <- tbl |>
      mutate(
        ts_resolution_requ_length = ts_point_count(
          start = min(ts_time_interval_start),
          end = max(ts_time_interval_end),
          resolution = unique(ts_resolution)
        ),
        ts_resolution_real_length = n_distinct(
          ts_point_position,
          na.rm = TRUE
        ),
        ts_resolution_ok =
          ts_resolution_real_length == ts_resolution_requ_length,
        .by = all_of(period_cols)
      )

    # filter on those periods which have missing timeseries
    # data points (ts_point_position)
    tbl_adj <- subset(
      x = tbl,
      subset = !ts_resolution_ok & !is.na(ts_point_position)
    )

    # check if there is any need to adjust the timeseries data points
    if (nrow(tbl_adj) > 0L) {
      # remove the to be adjusted rows from the base 'tbl'
      # or in other words stash the records with 'ok' resolution
      tbl <- subset(x = tbl, subset = ts_resolution_ok)

      # an omitted point repeats the last submitted one before it: look up
      # that source position for every position of each period (NA when
      # nothing was submitted before it)
      frame_tbl <- tbl_adj |>
        reframe(
          ts_source_position = {
            submitted <- sort(unique(ts_point_position))
            wanted <- seq_len(ts_resolution_requ_length[[1L]])
            c(NA, submitted)[findInterval(x = wanted, vec = submitted) + 1L]
          },
          ts_point_position = seq_along(ts_source_position),
          .by = all_of(period_cols)
        )

      # take over every row of the source point as it was submitted; joining
      # by period, no value can leak over from an adjacent one
      names(tbl_adj)[names(tbl_adj) == "ts_point_position"] <-
        "ts_source_position"
      tbl_adj <- left_join(
        x = frame_tbl,
        y = tbl_adj,
        by = c(period_cols, "ts_source_position"),
        relationship = "many-to-many"
      )
      tbl_adj[["ts_source_position"]] <- NULL

      # append the adjusted timeseries data points to the 'ok' timeseries data
      tbl <- bind_rows(tbl, tbl_adj) |>
        arrange(
          ts_time_interval_start,
          ts_time_interval_end,
          ts_point_position
        )
    }
  } else {
    # hints: https://eepublicdownloads.entsoe.eu/clean-documents/EDI/
    # Library/cim_based/
    # Introduction_of_different_Timeseries_possibilities__curvetypes
    # __with_ENTSO-E_electronic_document_v1.4.pdf
    cli_abort("The curve type is not defined, but {curve_type}!")
  }

  # calculate the 'ts_point_dt_start' values accordingly;
  # without a period end the local time zone is inferred from the start only
  has_end <- "ts_time_interval_end" %in% names(tbl)
  tbl <- tbl |>
    subset(
      subset = !is.na(ts_time_interval_start) & !is.na(ts_point_position)
    ) |>
    mutate(
      ts_point_dt_start = ts_point_starts(
        start = min(ts_time_interval_start),
        end = if (has_end) max(ts_time_interval_end) else NA,
        resolution = unique(ts_resolution),
        position = ts_point_position
      ),
      .by = all_of(group_cols)
    )

  # if tidy output is needed, then
  if (isTRUE(tidy_output)) {
    # set the not_needed_cols
    not_needed_cols <- c(
      "ts_point_position", "by", "ts_resolution_requ_length",
      "ts_resolution_real_length", "ts_resolution_ok"
    )

    # remove the not needed columns
    not_needed_cols <- base::intersect(
      x = not_needed_cols,
      y = names(tbl)
    )
    tbl[not_needed_cols] <- list(NULL)
  } else {
    # set the not_needed_cols
    not_needed_cols <- c(
      "ts_point_dt_start", "by", "ts_resolution_requ_length",
      "ts_resolution_real_length", "ts_resolution_ok"
    )

    # remove the not needed columns
    not_needed_cols <- base::intersect(
      x = not_needed_cols,
      y = names(tbl)
    )
    tbl[not_needed_cols] <- list(NULL)

    # nest the timeseries data points together with the prices given per
    # point, whose names do not start with 'ts_point_'
    point_cols <- c(
      ts_point_cols,
      base::intersect(
        x = c(
          "imbalance_price_amount", "procurement_price_amount",
          "financial_price_amount"
        ),
        y = names(tbl)
      )
    )
    tbl <- nest_cols(tbl = tbl, cols = point_cols, key = "ts_point")
  }

  # convert the original 'bid_ts_' column names back
  if (have_bid_ts_col) {
    names(tbl) <- names(tbl) |>
      str_replace_all(
        pattern = "^ts_",
        replacement = "bid_ts_"
      )
  }

  # return
  tbl
}


#' @title
#' Escape curly braces for the cli message functions
#'
#' @description
#' `cli_abort()` and its siblings treat their message as a glue template, so a
#' `{...}` in a text that comes from outside (e.g. a server message) would be
#' evaluated as R code. Doubled braces are printed literally.
#'
#' @param x Character vector or `NULL`.
#'
#' @return `x` with every curly brace doubled; `NULL` for `NULL`.
#'
#' @noRd
escape_braces <- function(x) {
  if (is.null(x)) return(NULL)
  gsub(pattern = "([{}])", replacement = "\\1\\1", x = x)
}


#' @title
#' Add the start time of each capacity level of an outage
#'
#' @description
#' An outage document describes the remaining capacity as points of an
#' `Available_Period`: each point holds from its own position until the next
#' one, or until the end of the period. The position alone is of no use in the
#' result table, so it is converted to a timestamp.
#'
#' @param tbl A data frame with snake_case column names.
#'
#' @return `tbl` with the extra `ts_available_period_point_dt_start` column
#'   (POSIXct, UTC); unchanged when it has no available period columns. The
#'   timestamp is `NA`, with a warning, when the resolution is not supported.
#'
#' @importFrom vctrs vec_group_loc
#' @importFrom cli cli_warn
#'
#' @noRd
add_available_period_starts <- function(tbl) {
  prefix <- "ts_available_period_"
  key_cols <- paste0(
    prefix, c("time_interval_start", "time_interval_end", "resolution")
  )
  position_col <- paste0(prefix, "point_position")
  if (!all(c(key_cols, position_col) %in% names(tbl))) return(tbl)

  starts <- as.POSIXct(x = rep(x = NA_real_, nrow(tbl)), tz = "UTC")
  groups <- vec_group_loc(tbl[key_cols])
  for (i in seq_len(nrow(groups))) {
    key <- groups$key[i, ]
    if (anyNA(unlist(key))) next
    loc <- groups$loc[[i]]
    starts[loc] <- tryCatch(
      expr = ts_point_starts(
        start = key[[1L]],
        end = key[[2L]],
        resolution = key[[3L]],
        position = tbl[[position_col]][loc]
      ),
      error = \(e) {
        cli_warn(
          "The capacity levels with resolution {key[[3L]]} are not dated."
        )
        as.POSIXct(x = NA_real_, tz = "UTC")
      }
    )
  }
  tbl[[paste0(prefix, "point_dt_start")]] <- starts
  tbl
}


#' @title
#' calculate offset URLs
#'
#' @param reason Character scalar. The reason text returned by the API that
#'   contains the allowed and requested document counts.
#' @param query_string Character scalar. The original API query string to
#'   augment with `offset` parameters.
#'
#' @return A character vector of query strings, each with an appended
#'   `&offset=` value covering all pages of the response.
#'
#' @importFrom stringr str_extract str_match str_remove_all
#' @importFrom cli cli_alert_info
#'
#' @noRd
calc_offset_urls <- function(reason, query_string) {
  # helper: try multiple patterns with capture groups, return first match
  extract_first_int <- function(text, patterns) {
    for (patt in patterns) {
      val <- str_match(string = text, pattern = patt)[, 2L]
      if (!is.na(val)) return(as.integer(val))
    }
    NA_integer_
  }

  # extract the number of the allowed and requested documents
  docs_allowed <- extract_first_int(
    text = reason,
    patterns = c(
      "allowed maximum \\(([0-9]{1,8})\\)",
      "allowed:\\s+([0-9]{1,8})"
    )
  )
  docs_requested <- extract_first_int(
    text = reason,
    patterns = c(
      "number of instances \\(([0-9]{1,8})\\)",
      "requested:\\s([0-9]{1,8})"
    )
  )

  # calculate how many offset round is needed
  all_offset_nr <- ceiling(docs_requested / docs_allowed)
  all_offset_seq <- (seq(all_offset_nr) - 1L) * docs_allowed

  # recompose offset URLs
  cli_alert_info("*** The request has been rephrased. ***")
  query_string <- query_string |>
    str_remove_all(pattern = "\\&offset=[0-9]+")
  paste0(query_string, "&offset=", all_offset_seq)
}


#' @title
#' read XML content from a zip compressed file
#'
#' @param temp_file_path Character scalar. Path to a temporary `.zip` file
#'   containing one or more XML files.
#'
#' @return A list of `xml_document` objects, one per XML file found inside the
#'   archive.
#'
#' @importFrom utils unzip
#' @importFrom xml2 read_xml
#' @importFrom cli cli_alert_success cli_abort
#'
#' @noRd
read_zipped_xml <- function(temp_file_path) {
  # decompress into a dedicated temporary directory, which is removed on exit,
  # so no extracted file is left behind next to the zip file
  exdir <- tempfile(pattern = "unzipped_")
  on.exit(unlink(x = exdir, recursive = TRUE), add = TRUE)

  # safely decompress zip file into several files on disk
  unzip_safe <- safely(unzip)
  unzipped_files <- unzip_safe(
    zipfile = temp_file_path,
    overwrite = TRUE,
    exdir = exdir
  )

  # read the xml content from each the decompressed files
  if (is.null(unzipped_files$error)) {
    unzipped_files$result |>
      lapply(FUN = \(x) {
        xml_content <- read_xml(x)
        cli_alert_success("{x} has been read in")
        xml_content
      })
  } else {
    cli_abort(escape_braces(conditionMessage(unzipped_files$error)))
  }
}


#' @title
#' Extract the readable text of an HTML error page
#'
#' @param resp An `httr2_response` with an HTML body.
#'
#' @return A character scalar: the non-blank text nodes of the page body,
#'   separated by single spaces (`""` when there is no body text).
#'
#' @importFrom httr2 resp_body_html
#' @importFrom xml2 xml_find_all xml_text
#'
#' @noRd
html_error_text <- function(resp) {
  texts <- resp |>
    resp_body_html(encoding = "utf-8") |>
    xml_find_all(xpath = "//body//text()") |>
    xml_text() |>
    trimws()
  paste(texts[nzchar(texts)], collapse = " ")
}


#' @title
#' Extract the Reason of an ENTSO-E acknowledgement document
#'
#' @param resp An `httr2_response` with an XML body.
#'
#' @return A named list of the `Reason` fields (normally `code` and `text`),
#'   or `NULL` when the root has no `Reason` child with element fields.
#'
#' @importFrom httr2 resp_body_xml
#' @importFrom xml2 xml_find_first xml_children xml_name xml_text
#'
#' @noRd
xml_error_reason <- function(resp) {
  # local-name() keeps the query independent of the document namespace
  reason <- resp |>
    resp_body_xml(encoding = "utf-8") |>
    xml_find_first(xpath = "/*/*[local-name()='Reason']")
  if (inherits(reason, "xml_missing")) return(NULL)
  fields <- xml_children(reason)
  if (length(fields) == 0L) return(NULL)
  vals <- as.list(xml_text(fields))
  names(vals) <- xml_name(fields)
  vals
}


#' @title
#' Build an ENTSO-E API request
#'
#' @param url Character scalar. The complete request URL (without token).
#' @param security_token Character scalar. The ENTSO-E API security token.
#'
#' @return An `httr2_request` with user agent, token header, timeout,
#'   a client-side rate limit and up to 3 tries on a busy answer (HTTP 503,
#'   527, 599) or a failure (timeout, dropped connection).
#'
#' @importFrom httr2 request req_user_agent req_verbose req_timeout
#' @importFrom httr2 req_retry req_headers req_throttle resp_status
#' @importFrom stats runif
#'
#' @noRd
build_api_req <- function(url, security_token) {
  url |>
    request() |>
    req_user_agent(string = user_agent_string) |>
    req_headers(SECURITY_TOKEN = security_token) |>
    req_verbose(
      header_req = FALSE,
      header_resp = TRUE,
      body_req = FALSE,
      body_resp = FALSE
    ) |>
    req_timeout(seconds = .req_timeout) |> # nolint: object_usage_linter.
    # stay under the platform limit of 400 requests / minute / user,
    # also when several requests run in parallel
    req_throttle(
      capacity = .req_per_minute, # nolint: object_usage_linter.
      fill_time_s = 60
    ) |>
    req_retry(
      max_tries = 3L,
      retry_on_failure = TRUE,
      is_transient = \(resp) {
        resp_status(resp) %in% .transient_status # nolint: object_usage_linter.
      },
      backoff = \(x) runif(n = 1L, min = 5, max = 15)
    )
}


#' @title
#' call request against the ENTSO-E API and converts the response into xml
#'
#' @param api_scheme Character scalar. URL scheme (default: `"https://"`).
#' @param api_domain Character scalar. API host
#'   (default: `"web-api.tp.entsoe.eu/"`).
#' @param api_name Character scalar. API path prefix (default: `"api?"`).
#' @param query_string Character scalar. The query portion of the URL
#'   (everything after `api?`).
#' @param security_token Character scalar. The ENTSO-E API security token.
#'
#' @return An `xml_document`, or a list of `xml_document` objects when the
#'   response is a ZIP archive or when pagination via offset is triggered.
#'   Throws an error on failure.
#'
#' @importFrom checkmate assert_string
#' @importFrom cli cli_h1 cli_alert
#'
#' @noRd
api_req <- function(
  api_scheme = .api_scheme, # nolint: object_usage_linter.
  api_domain = .api_domain, # nolint: object_usage_linter.
  api_name = .api_name, # nolint: object_usage_linter.
  query_string = NULL,
  security_token = NULL
) {
  assert_string(x = query_string)
  assert_string(x = security_token)
  url <- paste0(api_scheme, api_domain, api_name, query_string)
  cli_h1("API call")
  cli_alert("{url}&securityToken=<...>")

  # retrieve data from the API
  resp <- build_api_req(url = url, security_token = security_token) |>
    req_perform_safe()
  handle_api_resp(
    resp = resp,
    query_string = query_string,
    security_token = security_token
  )
}


#' @title
#' Call several ENTSO-E API requests in parallel
#'
#' @description
#' Performs the requests concurrently (at most
#' `getOption("entsoeapi.max_parallel", 4L)` at a time; set the option to 1
#' for strictly sequential calls) and processes each response like
#' api_req(). The first failing request, in the order of `query_strings`,
#' raises its error, as a sequential loop would.
#'
#' @param query_strings Character vector. Query portions of the URLs.
#' @param security_token Character scalar. The ENTSO-E API security token.
#'
#' @return A list with one element per query string, each what api_req()
#'   would return for it.
#'
#' @importFrom checkmate assert_character assert_string assert_count
#' @importFrom cli cli_h1 cli_alert
#' @importFrom httr2 req_perform_parallel
#'
#' @noRd
api_req_multi <- function(query_strings, security_token) {
  assert_character(x = query_strings, min.len = 1L, any.missing = FALSE)
  assert_string(x = security_token)
  if (length(query_strings) == 1L) {
    return(list(
      api_req(query_string = query_strings, security_token = security_token)
    ))
  }
  max_parallel <- getOption("entsoeapi.max_parallel", 4L)
  assert_count(x = max_parallel, positive = TRUE)

  urls <- paste0(.api_scheme, .api_domain, .api_name, query_strings) # nolint
  cli_h1("API calls ({length(urls)}, max. {max_parallel} in parallel)")
  for (url in urls) cli_alert("{url}&securityToken=<...>")

  reqs <- lapply(X = urls, FUN = build_api_req, security_token = security_token)
  resps <- req_perform_parallel(
    reqs = reqs,
    on_error = "continue",
    progress = FALSE,
    max_active = max_parallel
  )

  # req_perform_parallel() retries a busy answer (HTTP 503, 527, 599), but not
  # a failure such as a timeout or a dropped connection: retry those requests
  # one by one, which does
  failed <- which(
    vapply(X = resps, FUN = inherits, FUN.VALUE = TRUE, what = "httr2_failure")
  )
  for (i in failed) {
    retried <- req_perform_safe(req = reqs[[i]])
    resps[[i]] <- if (is.null(retried$error)) retried$result else retried$error
  }

  # failed requests come back as condition objects
  lapply(
    X = seq_along(resps),
    FUN = \(i) {
      resp <- if (inherits(x = resps[[i]], what = "httr2_response")) {
        list(result = resps[[i]], error = NULL)
      } else {
        list(result = NULL, error = resps[[i]])
      }
      handle_api_resp(
        resp = resp,
        query_string = query_strings[[i]],
        security_token = security_token
      )
    }
  )
}


#' @title
#' Process an ENTSO-E API response
#'
#' @description
#' Converts a successful response into XML (unzipping archives), turns API
#' error responses into informative errors, and requests the remaining
#' pages when the API asks for offset pagination.
#'
#' @param resp A list with elements `result` (an `httr2_response`) and
#'   `error` (a condition), as returned by req_perform_safe().
#' @param query_string Character scalar. The query string of the request.
#' @param security_token Character scalar. The ENTSO-E API security token.
#'
#' @return An `xml_document`, or a list of them (ZIP archive or offset
#'   pagination). Throws an error on failure.
#'
#' @importFrom cli cli_alert_success cli_abort
#' @importFrom httr2 resp_status resp_content_type resp_body_raw
#' @importFrom httr2 resp_body_xml resp_body_json resp_status_desc
#' @importFrom stringr str_detect
#'
#' @noRd
handle_api_resp <- function(resp, query_string, security_token) {
  if (is.null(x = resp$error)) {
    result_obj <- resp$result
    cli_alert_success("response has arrived")

    # if the get request is successful, then ...
    if (resp_status(resp = result_obj) == 200) {
      # retrieve content-type from response headers
      rhct <- resp_content_type(resp = result_obj)
      expt_zip <- c(
        "application/zip",
        "application/octet-stream"
      )
      expt_xml <- c(
        "text/xml",
        "application/xml"
      )

      # if the request is a zip file, then ...
      if (rhct %in% expt_zip) {
        # save raw data to disk from memory
        temp_file_path <- tempfile(fileext = ".zip")
        writeBin(
          object = resp_body_raw(resp = result_obj),
          con = temp_file_path
        )

        # read the xml content from each the decompressed files
        # and return with it
        temp_file_path |> read_zipped_xml()
      } else if (rhct %in% expt_xml) {
        # read the xml content from the response and return with it
        result_obj |> resp_body_xml(encoding = "UTF-8")
      } else {
        cli_abort(
          "Not known response content-type: \\
          {result_obj$headers$`content-type`}"
        )
      }
    } else {
      cli_abort(
        "Unexpected HTTP {resp_status(resp = result_obj)} response"
      )
    }
  } else {
    error_obj <- resp$error

    # retrieve content-type from response headers
    # the texts below come from the server: escape their braces, otherwise
    # cli_abort() would evaluate a {...} in them as R code
    if (isTRUE(error_obj$status == 503)) {
      cli_abort(escape_braces(error_obj$message))
    }
    if (is.null(error_obj$resp)) {
      cli_abort(escape_braces(error_obj$parent$message))
    }
    rhct <- resp_content_type(resp = error_obj$resp)
    expt_html <- c("text/html")
    expt_xml <- c("text/xml", "application/xml")
    expt_json <- c("text/json", "application/json")

    if (rhct %in% expt_html) {
      # extract reason code and text
      response_reason_code <- resp_status(error_obj$resp)
      response_reason_text <- html_error_text(resp = error_obj$resp)

      sprintf("%s: %s", response_reason_code, response_reason_text) |>
        escape_braces() |>
        cli_abort()
    }

    if (rhct %in% expt_xml) {
      # extract reason from reason text
      response_reason <- xml_error_reason(resp = error_obj$resp)

      if (!inherits(x = response_reason, what = "list") ||
            !identical(x = names(response_reason), y = c("code", "text"))) {
        cli_abort(
          "{resp_status(error_obj$resp)}: \\
          {resp_status_desc(error_obj$resp)}"
        )
      }

      if (response_reason$code == 999) {
        # check if query offsetting is forbidden
        offset_forbidden <- str_detect(
          string = query_string,
          pattern = sprintf(
            fmt = "(%s|%s|%s|%s|%s|%s)",
            "(?=.*documentType=A63)(?=.*businessType=A(46|85))",
            "(?=.*documentType=A65)(?=.*businessType=A85)",
            "(?=.*documentType=B09)(?=.*StorageType=archive)",
            "documentType=A91",
            "documentType=A92",
            "(?=.*documentType=A94)(?=.*auction.Type=A02)"
          )
        )

        # if offset usage is not forbidden, then ...
        if (isFALSE(offset_forbidden)) {
          # check if offset usage needed
          offset_needed <- str_detect(
            string = response_reason$text,
            pattern = "exceeds the allowed maximum"
          )

          # if offset usage needed and not forbidden, then ...
          if (isTRUE(offset_needed)) {
            # calculate offset URLs
            offset_query_strings <- calc_offset_urls(
              reason = response_reason$text,
              query_string = query_string
            )

            # request all the offset pages (in parallel)
            en_cont_list <- api_req_multi(
              query_strings = offset_query_strings,
              security_token = security_token
            )

            # extract_response() has to know that these are the pages of one
            # answer
            attr(x = en_cont_list, which = "paged") <- TRUE
            return(en_cont_list)
          }
        }

        cli_abort(escape_braces(paste(response_reason, collapse = "\n")))
      } else {
        cli_abort(escape_braces(paste(response_reason, collapse = "\n")))
      }
    }

    if (rhct %in% expt_json) {
      # extract the first error message of the JSON body
      response_reason_text <- json_error_text(resp = error_obj$resp)
      if (nzchar(response_reason_text)) {
        sprintf(
          "%s: %s", resp_status(error_obj$resp), response_reason_text
        ) |>
          escape_braces() |>
          cli_abort()
      }
    }

    # no readable reason in the body: report the HTTP status
    cli_abort(escape_braces(http_status_text(resp = error_obj$resp)))
  }
}


#' @title
#' Extract the first error message of a JSON error body
#'
#' @description
#' The API sends JSON error bodies in different shapes, e.g.
#' `{"uuAppErrorMap": {"<code>": {"message": "..."}}}`. The first non-empty
#' `message` field found at any depth is returned.
#'
#' @param resp An `httr2_response` with a JSON body.
#'
#' @return A character scalar, `""` when the body has no message or cannot
#'   be parsed.
#'
#' @importFrom httr2 resp_body_json
#'
#' @noRd
json_error_text <- function(resp) {
  body <- tryCatch(
    expr = resp_body_json(resp = resp, encoding = "utf-8"),
    error = function(e) NULL
  )
  find_message <- function(x) {
    if (!is.list(x)) return(NULL)
    msg <- x[["message"]]
    if (is.character(msg) && length(msg) == 1L && nzchar(msg)) return(msg)
    for (el in x) {
      found <- find_message(el)
      if (!is.null(found)) return(found)
    }
    NULL
  }
  msg <- find_message(body)
  if (is.null(msg)) "" else msg
}


#' @title
#' Describe the HTTP status of a response
#'
#' @param resp An `httr2_response`.
#'
#' @return A character scalar such as `"503: Service Unavailable"`, or just
#'   `"HTTP 599"` when the status code has no standard description.
#'
#' @importFrom httr2 resp_status resp_status_desc
#'
#' @noRd
http_status_text <- function(resp) {
  status <- resp_status(resp = resp)
  desc <- resp_status_desc(resp = resp)
  if (length(desc) == 1L && !is.na(desc) && nzchar(desc)) {
    sprintf("%s: %s", status, desc)
  } else {
    sprintf("HTTP %s", status)
  }
}


#' @title
#' safely call api_req() function
#'
#' @return A function wrapping `api_req()` via `safely()`, returning
#'   a list with `result` and `error` elements.
#'
#' @noRd
api_req_safe <- safely(api_req)


#' @title
#' safely call req_perform() function
#'
#' @return A function wrapping `httr2::req_perform()` via `safely()`,
#'   returning a list with `result` and `error` elements.
#'
#' @importFrom httr2 req_perform
#'
#' @noRd
req_perform_safe <- safely(req_perform)


#' @title
#' Validate and format a period_start/period_end pair
#'
#' @description
#' The end must not be before the start. They can be equal.
#'
#' @param period_start POSIXct or character timestamp.
#' @param period_end POSIXct or character timestamp.
#' @param period_length n day(s) or n year(s) denoted as a text or NULL.
#'   One can define the maximum allowed timespan between the period start date
#'   and the end date. If NULL is provided, then it means no check.
#'
#' @return A named list with elements `start` and `end`, each a character
#'   scalar in the format accepted by the ENTSO-E API.
#'
#' @importFrom lubridate years days %m+%
#' @importFrom stringr str_to_lower str_remove str_detect
#' @importFrom cli cli_abort
#' @importFrom checkmate assert_character
#'
#' @noRd
check_period <- function(period_start, period_end, period_length = NULL) {
  if (sum(is.null(period_start), is.null(period_end)) > 0L) {
    cli_abort("the period should have both start and end")
  }
  start <- url_posixct_format(period_start)
  end <- url_posixct_format(period_end)
  # both are UTC in YYYYmmddHHMM format; an equal start and end is a valid
  # request, e.g. for the outages at a given moment
  if (as.numeric(end) < as.numeric(start)) {
    cli_abort("period_end should not be before period_start!")
  }
  if (!is.null(period_length)) {
    # a date given as text is read as UTC, just like in the query string
    if (is.character(period_start)) {
      period_start <- as.POSIXct(x = start, format = "%Y%m%d%H%M", tz = "UTC")
    }
    if (is.character(period_end)) {
      period_end <- as.POSIXct(x = end, format = "%Y%m%d%H%M", tz = "UTC")
    }
    period_length <- str_to_lower(string = period_length) |>
      trimws()
    assert_character(
      x = period_length,
      pattern = "^[0-9]+\\s*(year|day)s?$"
    )
    period_nr <- str_remove(string = period_length, pattern = "(day|year)s?") |>
      as.integer()
    if (str_detect(string = period_length, pattern = "days?$")) {
      if (period_end > period_start + days(x = period_nr)) {
        cli_abort("{period_nr} day{?s} range limit should be applied!")
      }
    } else {
      # %m+%: one year after 29 February is 28 February, not NA
      if (period_end > period_start %m+% years(x = period_nr)) {
        cli_abort("{period_nr} year{?s} range limit should be applied!")
      }
    }
  }
  list(start = start, end = end)
}


#' @title
#' Perform an ENTSO-E API request and extract the response
#'
#' @param query_string Character scalar. The query string to append to the
#'   base API URL.
#' @param security_token Character scalar. The ENTSO-E security token.
#' @param tidy_output Logical scalar. Passed to `extract_response`.
#'
#' @return A [tibble::tibble()] with the queried data.
#'
#' @noRd
run_api_query <- function(query_string, security_token, tidy_output) {
  en_cont_list <- api_req_safe(
    query_string = query_string,
    security_token = security_token
  )
  extract_response(content = en_cont_list, tidy_output = tidy_output)
}


#' @title
#' Perform several ENTSO-E API requests in parallel and extract the responses
#'
#' @param query_strings Character vector. The query strings to append to the
#'   base API URL.
#' @param security_token Character scalar. The ENTSO-E security token.
#' @param tidy_output Logical scalar. Passed to `extract_response`.
#'
#' @return A list of tibbles, one per query string.
#'
#' @noRd
run_api_queries <- function(query_strings, security_token, tidy_output) {
  en_cont_list <- api_req_multi_safe(
    query_strings = query_strings,
    security_token = security_token
  )
  # a failed request aborts with the same message as run_api_query() does
  if (!is.null(en_cont_list$error)) {
    return(extract_response(content = en_cont_list, tidy_output = tidy_output))
  }
  lapply(
    X = en_cont_list$result,
    FUN = \(result) {
      extract_response(
        content = list(result = result, error = NULL),
        tidy_output = tidy_output
      )
    }
  )
}


#' @title
#' safely call api_req_multi() function
#'
#' @return A function wrapping `api_req_multi()` via `safely()`, returning
#'   a list with `result` and `error` elements.
#'
#' @noRd
api_req_multi_safe <- safely(api_req_multi)


#' @title
#' converts the given POSIXct or character timestamp into the acceptable format
#'
#' @param x A `POSIXct` value, a character string in a recognised date-time
#'   format, or `NULL`.
#'
#' @return A character scalar formatted as `"%Y%m%d%H%M"` (UTC), or `NULL`
#'   when `x` is `NULL`.
#'
#' @importFrom lubridate parse_date_time
#' @importFrom cli cli_abort cli_alert_warning
#'
#' @noRd
url_posixct_format <- function(x) {
  if (is.null(x)) return(NULL)

  if (inherits(x = x, what = "POSIXct")) {
    return(strftime(x = x, format = "%Y%m%d%H%M", tz = "UTC", usetz = FALSE))
  }

  if (inherits(x = x, what = "character")) {
    y <- parse_date_time(
      x = x,
      orders = c(
        "%Y-%m-%d %H:%M:%S",
        "%Y-%m-%d %H:%M",
        "%Y-%m-%d",
        "%Y.%m.%d %H:%M:%S",
        "%Y.%m.%d %H:%M",
        "%Y.%m.%d",
        "%Y%m%d%H%M%S",
        "%Y%m%d%H%M",
        "%Y%m%d"
      ),
      tz = "UTC",
      quiet = TRUE
    ) |>
      strftime(format = "%Y%m%d%H%M", tz = "UTC", usetz = FALSE)
    if (is.na(y)) {
      cli_abort(
        "Only the class POSIXct or '%Y-%m-%d %H:%M:%S' formatted text \\
        are supported by the converter."
      )
    }
    cli_alert_warning("The {x} value has been interpreted as UTC!")
    return(y)
  }

  cli_abort("The argument is not in an acceptable timestamp format!")
}


#' @title
#' downloads approved Energy Identification Codes
#'
#' @description
#' from ENTSO-E Transparency Platform under link "f"
#'
#' @param pd_scheme Character scalar. URL scheme for the public downloads site.
#' @param pd_domain Character scalar. Domain of the public downloads site.
#' @param pd_csv_eic Character scalar. Path segment for the CSV EIC endpoint.
#' @param f Character scalar. The CSV filename to download
#'   (e.g. `"X_eicCodes.csv"`).
#' @param sep Character scalar. The field separator used in the CSV file.
#'
#' @return A tibble of EIC codes parsed from the downloaded CSV file.
#'
#' @importFrom stringr str_replace_all str_detect
#' @importFrom utils read.table
#' @importFrom cli cli_abort cli_alert_danger
#'
#' @noRd
get_eiccodes <- function(
  pd_scheme = .pd_scheme,
  pd_domain = .pd_domain,
  pd_csv_eic = .pd_csv_eic,
  f = NA_character_,
  sep = ";"
) {
  # compose the complete url
  complete_url <- paste0(pd_scheme, pd_domain, pd_csv_eic, f)

  # reading input file into a character vector
  # and replacing erroneous semicolons to commas
  # unfortunately there is no general rule for that,
  # hence it must be set manually!!
  readlines_safe <- safely(readLines)
  content <- withCallingHandlers(
    expr = readlines_safe(con = complete_url, encoding = "UTF-8"),
    warning = \(w) {
      is_ifl <- conditionMessage(w) |>
        str_detect(pattern = "incomplete final line")
      if (is_ifl) invokeRestart("muffleWarning")
    }
  )
  if (is.null(content$error)) {
    lns <- content$result |>
      str_replace_all(c(
        "tutkimustehdas;\\sImatra" = "tutkimustehdas, Imatra",
        "; S\\.L\\.;"              = ", S.L.;",
        "\\$amp;"                  = "&"
      ))

    # reading lines as they would be a csv
    eiccodes <- read.table(
      text = lns,
      sep = sep,
      header = TRUE,
      na.strings = c("", "n / a", "n/a", "N/A", "-", "-------", "."),
      colClasses = "character",
      quote = '"',
      comment.char = ""
    )

    # trim character columns and replace empty fields with NA_character_
    eiccodes <- eiccodes |>
      lapply(FUN = \(x) {
        x <- trimws(x = enc2utf8(x = x), which = "both")
        x[x %in% ""] <- NA_character_
        x
      }) |>
      as_tbl()

    # rename columns to snakecase
    names(eiccodes) <- my_snakecase(eiccodes)

    # return
    eiccodes
  } else {
    cli_alert_danger(escape_braces(content$error$message))
    # return
    NULL
  }
}


#' @title
#' downloads all allocated Energy Identification Codes
#'
#' @description
#' from https://eepublicdownloads.blob.core.windows.net
#'
#' @param pd_scheme Character scalar. URL scheme for the public downloads site.
#' @param pd_domain Character scalar. Domain of the public downloads site.
#' @param pd_alloc_eic Character scalar. Path to the allocated EIC XML file.
#'
#' @return A tibble of all allocated EIC codes with snake_case column names,
#'   enriched with document-status definitions.
#'
#' @importFrom stats setNames runif
#' @importFrom httr2 request req_url_path_append req_user_agent resp_body_raw
#' @importFrom httr2 req_progress req_verbose req_timeout req_retry
#' @importFrom xml2 as_xml_document xml_contents xml_children xml_name xml_text
#' @importFrom cli cli_alert_success cli_progress_bar cli_progress_update
#' @importFrom cli cli_abort
#' @importFrom dplyr bind_cols select matches bind_rows rename any_of left_join
#' @importFrom dplyr relocate
#'
#' @noRd
get_all_allocated_eic <- function(
    pd_scheme = .pd_scheme, # nolint: object_usage_linter
    pd_domain = .pd_domain, # nolint: object_usage_linter
    pd_alloc_eic = .pd_alloc_eic # nolint: object_usage_linter
) {
  # define those variables as NULL which are used under non-standard evaluation
  doc_status_value <- NULL

  # Access lazy-loaded datasets via :: to ensure they are found regardless of
  # whether the package is attached (e.g. during build_readme() callr subprocess
  # where only namespace-loading via :: occurs, not library()-attachment).
  status_types <- entsoeapi::status_types

  # retrieve data XML from the public downloads site
  req <- paste0(pd_scheme, pd_domain) |>
    request() |>
    req_url_path_append(pd_alloc_eic) |>
    req_user_agent(string = user_agent_string) |>
    req_progress() |>
    req_verbose(
      header_req = FALSE,
      header_resp = TRUE,
      body_req = FALSE,
      body_resp = FALSE
    ) |>
    req_timeout(seconds = 120) |>
    req_retry(
      max_tries = 3L,
      backoff = \(x) runif(n = 1L, min = 5, max = 15)
    )
  resp <- req_perform_safe(req = req)

  if (is.null(resp$error)) {
    cli_alert_success("response has arrived")

    # read the xml content from each the decompressed files
    en_cont <- resp$result |>
      resp_body_raw() |>
      rawToChar() |>
      as_xml_document()

    # convert XML to table
    result_tbl <- tryCatch(
      expr = {
        nodesets <- xml_contents(x = en_cont)

        # detect the number of children for each element
        children_of_nodes <- nodesets |>
          vapply(FUN = number_of_children, FUN.VALUE = integer(1L))

        # compose a sub table from the first level data
        first_level_tbl <- nodesets[children_of_nodes == 0L] |>
          extract_nodesets() |>
          bind_cols()

        # remove the not needed columns from the first_level_tbl
        not_needed_patt <- paste(
          "^(sender|receiver)_MarketParticipant\\.",
          "^mRID$|^type$",
          sep = "|"
        )
        first_level_tbl <- first_level_tbl |>
          select(!matches(match = not_needed_patt))

        # compose a sub table from the second level data
        second_level_length <- nodesets[children_of_nodes > 0L] |>
          length()
        prb_envir2 <- parent.frame()
        cli_progress_bar(
          name = "converting",
          total = second_level_length,
          .envir = prb_envir2
        )
        second_level_tbl <- nodesets[children_of_nodes > 0L] |>
          lapply(
            FUN = \(x) {
              cli_progress_update(.envir = prb_envir2)
              # extract names and values directly via xml2 (C-level)
              children <- xml_children(x)
              nms <- xml_name(children)
              vals <- xml_text(children)
              # collapse duplicated names
              if (anyDuplicated(nms)) {
                unique_nms <- unique(nms)
                vals <- unique_nms |>
                  vapply(
                    FUN = \(nm) paste(vals[nms == nm], collapse = " - "),
                    FUN.VALUE = character(1L)
                  )
                nms <- unique_nms
              }
              # return as named list (defer tibble creation to bind_rows)
              setNames(as.list(vals), nms)
            }
          ) |>
          Filter(f = length) |>
          bind_rows()

        # combine the first level and the second levels tables together
        bind_cols(first_level_tbl, second_level_tbl)
      },
      error = \(e) {
        cli_abort(
          "The XML document has an unexpected tree structure! {e}"
        )
      }
    )

    if (nrow(result_tbl) == 0L) {
      cli_abort("The XML document has an unexpected tree structure!")
    }

    # rename columns to snakecase
    result_tbl <- result_tbl |>
      rename(any_of(c(
        eic_code = "mRID",
        docStatusValue = "docStatus"
      )))
    names(result_tbl) <- my_snakecase(result_tbl)

    # replace empty character fields with NA_character_
    result_tbl[] <- lapply(X = result_tbl, FUN = \(x) {
      x[x %in% ""] <- NA_character_
      x
    })

    # add eic_code_doc_status definitions to codes
    result_tbl <- left_join(
      x = result_tbl,
      y = status_types |>
        subset(select = c("code", "title")) |>
        setNames(nm = c("doc_status_value", "doc_status")),
      by = "doc_status_value"
    ) |>
      relocate(doc_status, .after = doc_status_value)

    # return with the xml content list
    as_tbl(result_tbl)
  } else {
    cli_abort("{resp$error$message} {req$url}")
  }
}


#' @title
#' an own version of snakecase::to_snakecase() function
#'
#' @description
#' read and convert the column names of the provided data frame
#' into the required snakecase format
#'
#' @param tbl A data.frame whose column names are to be converted.
#'
#' @return A character vector of snake_case column names, with
#'   domain-specific adjustments applied.
#'
#' @importFrom checkmate assert_data_frame
#' @importFrom stringr str_replace_all
#' @importFrom snakecase to_snake_case
#'
#' @noRd
my_snakecase <- function(tbl) {
  assert_data_frame(x = tbl)

  # the conversion is element-wise and column names repeat across
  # responses, so only names not seen before in this session are converted
  nms <- names(tbl)
  known <- snakecase_memo$map
  new_nms <- unique(nms[!nms %in% names(known)])
  if (length(new_nms) > 0L) {
    converted <- snakecase_names(new_nms)
    names(converted) <- new_nms
    known <- c(known, converted)
    snakecase_memo$map <- known
  }
  unname(known[nms])
}


#' @title
#' Session cache of my_snakecase() conversions
#'
#' @noRd
snakecase_memo <- new.env(parent = emptyenv())
snakecase_memo$map <- character(0L)


#' @title
#' Convert raw XML column names into the package's snake_case names
#'
#' @param nms A character vector of raw column names.
#'
#' @return A character vector of converted names, the same length as `nms`.
#'
#' @importFrom stringr str_replace_all
#' @importFrom snakecase to_snake_case
#'
#' @noRd
snakecase_names <- function(nms) {
  nms |>
    str_replace_all(
      c(
        "mRID" = "mrid",
        "TimeSeries" = "ts",
        "^process" = "",
        "unavailability_Time_Period" = "unavailability",
        "ts.[pP]roduction_RegisteredResource.pSRType" = "ts.production",
        "ts.[pP]roduction_RegisteredResource" = "ts.production",
        "ts.[aA]sset_RegisteredResource.pSRType" = "ts.asset",
        "ts.[aA]sset_RegisteredResource" = "ts.asset",
        "[pP]owerSystemResources" = "psr",
        "eICCode" = "eicCode",
        "aCERCode" = "acerCode",
        "vATCode" = "vatCode",
        "eICParent" = "eic_parent",
        "eICResponsible" = "eicResponsible",
        "EICCode_MarketDocument" = "eicCode"
      )
    ) |>
    to_snake_case() |>
    str_replace_all(
      c(
        "psr_type_psr_type" = "psr_type",
        "asset_psr_type" = "psr_type",
        "_direction_direction" = "_direction",
        "eic_code_eic_code_" = "eic_code_",
        "_names_name" = "_name",
        "ts_mkt_psr_type_voltage_psr_" = "",
        "ts_mkt_psr_type_production_psr_" = "",
        "ts_mkt_psr_type_nominal_ip_psr_" = "ts_registered_resource_",
        "ts_mkt_psr_type_generating_unit_psr_(generating_unit_)?" =
          "ts_generating_unit_",
        "ts_implementation_date_and_or_time_date" = "ts_implementation_date",
        "_(wind|solar)_power_feedin" = "",
        "ts_period_" = "ts_",
        "_quantity_quantity" = "_quantity",
        "_market_product_market_product" = "_market_product",
        "_attribute_instance_component" = "",
        "ts_type_market_agreement_type" = "market_agreement_type",
        "ts_contract_market_agreement_type" = "market_agreement_type",
        "ts_point_constraint_ts_" = "constraint_ts_",
        "ts_point_constraint_" = "",
        "ts_point_imbalance_" = "imbalance_",
        "ts_point_procurement_" = "procurement_",
        "ts_point_financial_" = "financial_",
        "financial_price_price_" = "financial_price_",
        "ts_monitored_registered_resource_" = "ts_monitored_",
        "_ptdf_domain_p_tdf_quantity" = "_ptdf_domain_quantity",
        "_flow_based_study_domain_flow_based_margin_quantity" =
          "_flow_based_study_domain_margin_quantity",
        "attribute_instance_component_attribute" =
          "instance_component_attribute",
        "last_request_date_and_or_time_date" = "last_request_date",
        "eic_responsible_market_participant_mrid" =
          "responsible_market_participant_mrid",
        "eic_code_market_participant_vat_code_name" =
          "market_participant_vat_code_name",
        "eic_code_market_participant_acer_code_name" =
          "market_participant_acer_code_name",
        "eic_parent_market_document_mrid" = "parent_market_document_mrid",
        "ts_quantity_measurement_unit_name" = "ts_quantity_measure_unit_name"
      )
    )
}


#' @title
#' Merge a lookup table onto a table by key column
#'
#' @description
#' A `match()`-based left join for code -> definition lookups. It adds a
#' single column, keeps the row order and count of `x` (the first match wins
#' if `y` repeats a key), and mirrors `dplyr::left_join(suffix = c("_x",
#' "_y"))` naming: when `x` already has the value column, that one is
#' renamed to `*_x` and the looked-up one is appended as `*_y`.
#'
#' @param x A data.frame to enrich.
#' @param y A lookup data.frame containing source columns.
#' @param from_cols Character vector of length 2: the source column names in `y`
#'   (key column first, value column second).
#' @param to_cols Character vector of length 2: the target column names to use
#'   after renaming (key column first, value column second).
#'
#' @return `x` with the looked-up value column appended.
#'
#' @noRd
lookup_merge <- function(x, y, from_cols, to_cols) {
  key_col <- to_cols[[1L]]
  val_col <- to_cols[[2L]]
  vals <- y[[from_cols[[2L]]]][match(
    x = x[[key_col]],
    table = y[[from_cols[[1L]]]]
  )]
  if (val_col %in% names(x)) {
    names(x)[names(x) == val_col] <- paste0(val_col, "_x")
    val_col <- paste0(val_col, "_y")
  }
  x[[val_col]] <- vals
  x
}


#' @title
#' add type names to codes
#'
#' @param tbl A tibble containing type-code columns (e.g. `type`,
#'   `ts_business_type`) to enrich with human-readable definitions.
#'
#' @return The input tibble with additional `*_def` columns appended for
#'   each matched type-code column.
#'
#' @importFrom cli cli_alert_info
#'
#' @noRd
add_type_names <- function(tbl) {
  # Access lazy-loaded datasets via :: to ensure they are found regardless of
  # whether the package is attached (e.g. during build_readme() callr subprocess
  # where only namespace-loading via :: occurs, not library()-attachment).
  asset_types <- entsoeapi::asset_types
  auction_types <- entsoeapi::auction_types
  business_types <- entsoeapi::business_types
  contract_types <- entsoeapi::contract_types
  direction_types <- entsoeapi::direction_types
  energy_product_types <- entsoeapi::energy_product_types
  message_types <- entsoeapi::message_types
  process_types <- entsoeapi::process_types
  role_types <- entsoeapi::role_types
  price_category_types <- entsoeapi::price_category_types
  price_component_types <- entsoeapi::price_component_types

  # specification: col -> lookup table, definition column name
  type_specs <- list(
    list(
      col = "type",
      lookup = message_types,
      def = "type_def"
    ),
    list(
      col = "ts_business_type",
      lookup = business_types,
      def = "ts_business_type_def"
    ),
    list(
      col = "ts_mkt_psr_type",
      lookup = asset_types,
      def = "ts_mkt_psr_type_def"
    ),
    list(
      col = "ts_generating_unit_psr_type",
      lookup = asset_types,
      def = "ts_generating_unit_psr_type_def"
    ),
    list(
      col = "ts_asset_psr_type",
      lookup = asset_types,
      def = "ts_asset_psr_type_def"
    ),
    list(
      col = "ts_production_psr_type",
      lookup = asset_types,
      def = "ts_production_psr_type_def"
    ),
    list(
      col = "process_type",
      lookup = process_types,
      def = "process_type_def"
    ),
    list(
      col = "ts_product",
      lookup = energy_product_types,
      def = "ts_product_def"
    ),
    list(
      col = "market_agreement_type",
      lookup = contract_types,
      def = "market_agreement_type_def"
    ),
    list(
      col = "ts_auction_type",
      lookup = auction_types,
      def = "ts_auction_type_def"
    ),
    list(
      col = "subject_market_participant_market_role_type",
      lookup = role_types,
      def = "subject_market_participant_market_role_type_def"
    ),
    list(
      col = "bid_ts_flow_direction",
      lookup = direction_types,
      def = "bid_ts_flow_direction_def"
    ),
    list(
      col = "financial_price_direction",
      lookup = direction_types,
      def = "financial_price_direction_def"
    ),
    list(
      col = "imbalance_price_category",
      lookup = price_category_types,
      def = "imbalance_price_category_def"
    ),
    list(
      col = "financial_price_descriptor_type",
      lookup = price_component_types,
      def = "financial_price_descriptor_type_def"
    ),
    list(
      col = "constraint_ts_business_type",
      lookup = business_types,
      def = "constraint_ts_business_type_def"
    )
  )

  tbl_names <- names(tbl)
  affected_cols <- character(0)

  for (spec in type_specs) {
    if (spec$col %in% tbl_names) {
      affected_cols <- c(affected_cols, spec$col)
      tbl <- lookup_merge(
        x = tbl,
        y = spec$lookup,
        from_cols = c("code", "title"),
        to_cols = c(spec$col, spec$def)
      )
    }
  }

  if (length(affected_cols) > 0L) {
    cli_alert_success("Additional type names have been added!")
  }

  tbl
}


#' @title
#' get & adjust resource_object_eic() table
#'
#' @return A tibble with columns `ts_registered_resource_mrid` and
#'   `ts_registered_resource_name`, derived from `resource_object_eic()` and
#'   cached in memory, or `NULL` when the EIC file could not be downloaded.
#'
#' @importFrom dplyr rename_with rename
#' @importFrom snakecase to_snake_case
#'
#' @noRd
get_resource_object_eic <- function() {
  # define those variables as NULL which are used under non-standard evaluation
  eic_code <- eic_long_name <- NULL

  cache_get_or_compute(
    key = "resource_object_eic_name_key",
    label = "resource_object_eic table",
    compute_fn = function() {
      eic_tbl <- resource_object_eic()
      if (is.null(eic_tbl)) return(NULL)
      eic_tbl |>
        subset(select = c("eic_code", "eic_long_name")) |>
        rename_with(to_snake_case) |>
        rename(
          ts_registered_resource_mrid = eic_code,
          ts_registered_resource_name = eic_long_name
        )
    }
  )
}


#' @title
#' warn that EIC names could not be added
#'
#' @param file Character scalar. The EIC file whose download failed.
#'
#' @return `NULL`, invisibly. Called for its side effect (a warning).
#'
#' @importFrom cli cli_warn
#'
#' @noRd
warn_eic_names_missing <- function(file) {
  cli_warn(c(
    "The EIC names could not be added: {.file {file}} could not be downloaded.",
    "i" = "The {.code *_name} columns are {.code NA}, except for the \\
    names returned by the API itself; the next query retries."
  ))
  invisible(NULL)
}


#' @title
#' add names to EIC codes
#'
#' @param tbl A tibble containing EIC mRID columns (e.g.
#'   `ts_in_domain_mrid`) to enrich with human-readable names.
#'
#' @return The input tibble with additional `*_name` columns appended for
#'   each matched EIC mRID column, or an empty `data.frame` when `tbl` is
#'   `NULL`. A `ts_registered_resource_name` returned by the API is kept where
#'   the EIC file has no name for the code.
#'
#' @importFrom dplyr select coalesce
#' @importFrom cli cli_alert_success
#' @importFrom stringr str_subset str_replace
#'
#' @noRd
add_eic_names <- function(tbl) {
  if (is.null(tbl)) return(data.frame())

  affected_cols <- character(0L)

  # special case: ts_registered_resource_mrid uses a different lookup table
  if ("ts_registered_resource_mrid" %in% names(tbl)) {
    resource_object_eic <- get_resource_object_eic()
    if (is.null(resource_object_eic)) {
      warn_eic_names_missing(file = "W_eicCodes.csv")
      resource_object_eic <- data.frame(
        ts_registered_resource_mrid = character(0L),
        ts_registered_resource_name = character(0L)
      )
    }
    affected_cols <- c(affected_cols, "ts_registered_resource_mrid")
    # some endpoints return the name, too: it fills the gaps of the EIC file
    is_api_name <- names(tbl) == "ts_registered_resource_name"
    names(tbl)[is_api_name] <- "api_resource_name"
    tbl <- merge(
      x = tbl,
      y = resource_object_eic,
      by = "ts_registered_resource_mrid",
      all.x = TRUE
    )
    if (any(is_api_name)) {
      tbl$ts_registered_resource_name <- coalesce(
        tbl$ts_registered_resource_name,
        tbl$api_resource_name
      )
      tbl$api_resource_name <- NULL
    }
  }

  # specification: eic_code column -> eic_name column
  eic_specs <- list(
    c("ts_bidding_zone_domain_mrid",
      "ts_bidding_zone_domain_name"),
    c("ts_in_bidding_zone_domain_mrid",
      "ts_in_bidding_zone_domain_name"),
    c("ts_out_bidding_zone_domain_mrid",
      "ts_out_bidding_zone_domain_name"),
    c("ts_in_domain_mrid",
      "ts_in_domain_name"),
    c("ts_out_domain_mrid",
      "ts_out_domain_name"),
    c("area_domain_mrid",
      "area_domain_name"),
    c("control_area_domain_mrid",
      "control_area_domain_name"),
    c("ts_acquiring_domain_mrid",
      "ts_acquiring_domain_name"),
    c("ts_connecting_domain_mrid",
      "ts_connecting_domain_name"),
    c("bid_ts_acquiring_domain_mrid",
      "bid_ts_acquiring_domain_name"),
    c("bid_ts_connecting_domain_mrid",
      "bid_ts_connecting_domain_name"),
    c("domain_mrid",
      "domain_name"),
    c("constraint_ts_monitored_ptdf_domain_mrid",
      "constraint_ts_monitored_ptdf_domain_name")
  )

  tbl_names <- names(tbl)

  specs_idx <- eic_specs |>
    vapply(FUN = \(es) pluck(es, 1L) %in% tbl_names, FUN.VALUE = TRUE) |>
    which()
  if (length(specs_idx) > 0L) {
    area_eic_name <- cache_get_or_compute(
      key = "area_eic_name_key",
      label = "area_eic_name table",
      compute_fn = \() {
        eic_tbl <- fetch_eic_csv(
          csv_file = "Y_eicCodes.csv",
          cache_key = "area_eic_df_key"
        )
        if (is.null(eic_tbl)) return(NULL)
        eic_tbl |>
          subset(select = c("eic_code", "eic_long_name")) |>
          mutate(
            eic_name = str_c( # nolint: object_usage_linter.
              eic_long_name, # nolint: object_usage_linter.
              collapse = " - "
            ),
            .by = eic_code # nolint: object_usage_linter.
          ) |>
          select(eic_code, eic_name) # nolint: object_usage_linter.
      },
      loud = FALSE
    )
    if (is.null(area_eic_name)) {
      warn_eic_names_missing(file = "Y_eicCodes.csv")
      area_eic_name <- data.frame(
        eic_code = character(0L),
        eic_name = character(0L)
      )
    }

    for (spec in eic_specs[specs_idx]) {
      tbl <- lookup_merge(
        x = tbl,
        y = area_eic_name,
        from_cols = c("eic_code", "eic_name"),
        to_cols = spec
      )
    }
    if (nrow(area_eic_name) > 0L) {
      cli_alert_success("Additional eic names have been added!")
    }
  }

  tbl
}


#' @title
#' Describe the reasons of rows having several of them
#'
#' @param codes Character vector; the reason codes of each row, separated by
#'   `.reason_sep`.
#' @param texts Character vector of the same length; the texts belonging to
#'   the codes, separated likewise. `NULL` when the document has no texts.
#'
#' @return A character vector with one `"text - definition"` per reason,
#'   separated by `" | "`.
#'
#' @noRd
define_reasons <- function(codes, texts = NULL) {
  reason_code_types <- entsoeapi::reason_code_types
  split_values <- \(x) {
    # the closing separator keeps an empty last value
    paste0(x, .reason_sep) |>
      strsplit(split = .reason_sep, fixed = TRUE) |>
      unlist()
  }
  describe <- function(code, text) {
    title <- reason_code_types$title[match(code, reason_code_types$code)]
    length(text) <- length(code)
    both <- Map(f = c, text, title)
    vapply(
      X = both,
      FUN = \(x) paste(x[!is.na(x) & nzchar(x)], collapse = " - "),
      FUN.VALUE = character(1L)
    ) |>
      paste(collapse = " | ")
  }
  # the same few combinations recur on every point of a series
  if (is.null(texts)) texts <- rep(x = NA_character_, times = length(codes))
  key <- paste(codes, texts, sep = "\r")
  first <- which(!duplicated(key))
  described <- vapply(
    X = first,
    FUN = \(i) {
      describe(
        code = split_values(codes[[i]]),
        text = if (is.na(texts[[i]])) NA else split_values(texts[[i]])
      )
    },
    FUN.VALUE = character(1L)
  )
  described[match(x = key, table = key[first])]
}


#' @title
#' add definitions to codes
#'
#' @param tbl A tibble containing code columns (e.g. `doc_status_value`,
#'   `reason_code`) to enrich with human-readable definitions.
#'
#' @return The input tibble with additional definition columns appended for
#'   each matched code column, or an empty `data.frame` when `tbl` is `NULL`.
#'
#' @importFrom stringr str_subset str_replace
#' @importFrom dplyr all_of
#' @importFrom cli cli_alert_success
#'
#' @noRd
add_definitions <- function(tbl) {
  if (is.null(tbl)) return(data.frame())

  # pre-define lookup tables
  category_types <- entsoeapi::category_types
  direction_types <- entsoeapi::direction_types
  status_types <- entsoeapi::status_types
  reason_code_types <- entsoeapi::reason_code_types
  object_aggregation_types <- entsoeapi::object_aggregation_types

  # specification for simple definition merges (order matters for column order)
  def_specs <- list(
    list(
      col = "doc_status_value",
      lookup = status_types,
      def = "doc_status"
    ),
    list(
      col = "ts_auction_category",
      lookup = category_types,
      def = "ts_auction_category_def"
    ),
    list(
      col = "ts_flow_direction",
      lookup = direction_types,
      def = "ts_flow_direction_def"
    ),
    list(
      col = "ts_object_aggregation",
      lookup = object_aggregation_types,
      def = "ts_object_aggregation_def"
    )
  )

  tbl_names <- names(tbl)
  affected_cols <- character(0L)
  specs_idx <- def_specs |>
    vapply(FUN = \(ds) pluck(ds, 1L) %in% tbl_names, FUN.VALUE = TRUE) |>
    which()

  if (length(specs_idx) > 0L) {
    for (spec in def_specs[specs_idx]) {
      affected_cols <- c(affected_cols, spec$col)
      tbl <- lookup_merge(
        x = tbl,
        y = spec$lookup,
        from_cols = c("code", "title"),
        to_cols = c(spec$col, spec$def)
      )
    }
  }

  # check existence of reason_code column
  merge_reason_codes <- function(tbl, prefix, affected_cols) {
    code_cols <- str_subset(
      string = names(tbl),
      pattern = paste0("^", prefix, "reason_code(|_[0-9])")
    )
    if (length(code_cols) == 0L) return(list(tbl = tbl, cols = affected_cols))
    code_col <- paste0(prefix, "reason_code")
    text_col <- paste0(prefix, "reason_text")
    # rows with several reasons: a definition is looked up for each of them
    several <- if (code_col %in% code_cols) {
      grep(pattern = .reason_sep, x = tbl[[code_col]], fixed = TRUE)
    }
    several_texts <- define_reasons(
      codes = tbl[[code_col]][several],
      texts = tbl[[text_col]][several]
    )
    for (rc_col in code_cols) {
      affected_cols <- c(affected_cols, rc_col)
      tbl <- lookup_merge(
        x = tbl,
        y = reason_code_types,
        from_cols = c("code", "title"),
        to_cols = c(
          rc_col,
          str_replace(string = rc_col, pattern = "_code", replacement = "_text")
        )
      )
    }
    text_cols <- str_subset(
      string = names(tbl),
      pattern = paste0("^", prefix, "reason_text(|_[0-9|_x|_y])")
    )
    if (length(text_cols) > 1L) {
      tbl <- tbl |>
        unite_cols(col = text_col, cols = text_cols) |>
        unite_cols(col = code_col, cols = code_cols)
    }
    if (length(several) > 0L) {
      tbl[[text_col]][several] <- several_texts
      tbl[[code_col]][several] <- str_replace_all(
        string = tbl[[code_col]][several],
        pattern = .reason_sep,
        replacement = " | "
      )
    }
    list(tbl = tbl, cols = affected_cols)
  }
  rc_result <- merge_reason_codes(
    tbl = tbl, prefix = "", affected_cols = affected_cols
  )
  tbl <- rc_result$tbl
  affected_cols <- rc_result$cols
  rc_result <- merge_reason_codes(
    tbl = tbl, prefix = "ts_", affected_cols = affected_cols
  )
  tbl <- rc_result$tbl
  affected_cols <- rc_result$cols
  rc_result <- merge_reason_codes(
    tbl = tbl, prefix = "ts_point_", affected_cols = affected_cols
  )
  tbl <- rc_result$tbl
  affected_cols <- rc_result$cols
  # few points have a reason: it is missing, not empty, for the others
  point_reason_cols <- base::intersect(
    x = c("ts_point_reason_code", "ts_point_reason_text"),
    y = names(tbl)
  )
  for (pr_col in point_reason_cols) {
    tbl[[pr_col]][!nzchar(tbl[[pr_col]])] <- NA_character_
  }

  if (length(affected_cols) > 0L) {
    cli_alert_success("Additional definitions have been added!")
  }

  tbl
}


#' @title
#' Parse ENTSO-E ISO 8601 timestamps into UTC POSIXct
#'
#' @description
#' Timestamp columns are highly repetitive (e.g. one interval start per
#' time series repeated on every point row), so only the distinct values
#' are parsed and the result is expanded back with match().
#'
#' @param x Character vector of timestamps like `"2024-01-01T23:00Z"`.
#'
#' @return A POSIXct vector in UTC, the same length as `x`.
#'
#' @noRd
parse_utc_ts <- function(x) {
  ux <- unique(x)
  as.POSIXct(
    x = ux,
    tryFormats = c(
      "%Y-%m-%dT%H:%MZ", "%Y-%m-%dT%H:%M:%SZ", "%Y-%m-%dT%H:%M:%OSZ"
    ),
    tz = "UTC"
  )[match(x = x, table = ux)]
}


#' @title
#' convert xml content to table new version
#'
#' @param xml_content An `xml_document` to convert.
#' @param tidy_output Logical. If `TRUE`, the result is returned in a flat,
#'   tidy format. If `FALSE` (the default), time-series point columns are
#'   nested.
#'
#' @return A tibble with snake_case column names, enriched with type
#'   definitions, EIC names, and additional definitions.
#'
#' @importFrom xml2 xml_contents
#' @importFrom cli cli_abort cli_progress_bar cli_progress_update
#' @importFrom stringr str_subset str_remove_all str_c str_detect
#' @importFrom dplyr select all_of mutate across matches arrange
#'
#' @noRd
xml_to_table <- function(xml_content, tidy_output = FALSE) {
  is_xml_document <- inherits(x = xml_content, what = "xml_document")
  if (isFALSE(is_xml_document)) {
    cli_abort("The {.arg xml_content} should be an xml document!")
  }

  # extract nodesets from the XML document and process
  result_tbl <- tryCatch(
    expr = xml_contents(xml_content) |> extract_leaf_twig_branch(),
    error = \(e) {
      cli_abort("The XML document has an unexpected tree structure! {e}")
    }
  )

  # merge the related date and time columns into datetime column
  for (pref in c("start_", "end_")) {
    date_col <- str_subset(
      string = names(result_tbl),
      pattern = paste0(pref, "DateAndOrTime\\.date")
    )
    time_col <- str_subset(
      string = names(result_tbl),
      pattern = paste0(pref, "DateAndOrTime\\.time")
    )
    if (length(date_col) == 1L && length(time_col) == 1L) {
      datetime_col <- date_col |>
        str_remove_all(pattern = "AndOr|\\.date$")
      result_tbl[[datetime_col]] <- str_c(
        result_tbl[[date_col]],
        result_tbl[[time_col]],
        sep = "T"
      )
      result_tbl <- result_tbl |>
        select(!all_of(c(date_col, time_col)))
    }
  }

  # convert datetime-like columns to POSIXct and numeric-like columns to numeric
  result_tbl <- result_tbl |>
    mutate(
      across(
        matches("[tT]ime$|start$|end$"),
        parse_utc_ts
      )
    ) |>
    mutate(
      across(
        matches(
          match = "number$|position$|quantity$|nominalP$|amount$",
          ignore.case = TRUE
        ),
        ~ as.numeric(x = .x)
      )
    )

  # the start of validity of a master data record is a day without time
  impl_date_col <- "TimeSeries.implementation_DateAndOrTime.date"
  if (impl_date_col %in% names(result_tbl)) {
    result_tbl[[impl_date_col]] <- as.Date(x = result_tbl[[impl_date_col]])
  }

  # if 'TimeSeries.mRID' can be converted to numeric then convert it
  if ("TimeSeries.mRID" %in% names(result_tbl)) {
    ts_mrid_is_num <- str_detect(
      string = result_tbl[["TimeSeries.mRID"]],
      pattern = "^[0-9]+$"
    ) |>
      all()
    if (ts_mrid_is_num) {
      result_tbl <- result_tbl |>
        mutate(
          TimeSeries.mRID = as.numeric(x = TimeSeries.mRID)
        )
    }
  }

  # rename columns to snakecase
  names(result_tbl) <- my_snakecase(tbl = result_tbl)

  # date the capacity levels of an outage
  result_tbl <- add_available_period_starts(tbl = result_tbl)

  # adjust the table according to tidy_output value
  result_tbl <- tidy_or_not(tbl = result_tbl, tidy_output = tidy_output)

  # add type names to codes
  result_tbl <- add_type_names(tbl = result_tbl)

  # add eic names to eic codes
  result_tbl <- add_eic_names(tbl = result_tbl)

  # add definitions to codes
  result_tbl <- add_definitions(tbl = result_tbl)

  # select and reorder columns
  needed_cols <- c(
    "ts_bidding_zone_domain_mrid",
    "ts_bidding_zone_domain_name",
    "ts_in_bidding_zone_domain_mrid",
    "ts_in_bidding_zone_domain_name",
    "ts_out_bidding_zone_domain_mrid",
    "ts_out_bidding_zone_domain_name",
    "domain_mrid",
    "domain_name",
    "area_domain_mrid",
    "area_domain_name",
    "control_area_domain_mrid",
    "control_area_domain_name",
    "ts_in_domain_mrid", "ts_in_domain_name",
    "ts_out_domain_mrid", "ts_out_domain_name",
    "ts_production_mrid", "ts_production_name",
    "ts_production_psr_mrid",
    "ts_production_psr_name",
    "ts_connecting_domain_mrid",
    "ts_connecting_domain_name",
    "ts_acquiring_domain_mrid",
    "ts_acquiring_domain_name",
    "bid_ts_connecting_domain_mrid",
    "bid_ts_connecting_domain_name",
    "bid_ts_acquiring_domain_mrid",
    "bid_ts_acquiring_domain_name",
    "bid_ts_mrid", "bid_ts_auction_mrid",
    "ts_product", "ts_product_def",
    "doc_status_value", "doc_status",
    "ts_mkt_psr_type_psr_mrid",
    "ts_mkt_psr_type_psr_name",
    "ts_registered_resource_mrid",
    "ts_registered_resource_name",
    "ts_registered_resource_location_name",
    "ts_generating_unit_mrid",
    "ts_generating_unit_name",
    "ts_generating_unit_location_name",
    "ts_asset_location_name",
    "ts_asset_mrid", "ts_asset_name",
    "ts_production_mrid", "ts_production_name",
    "ts_production_location_name",
    "subject_market_participant_market_role_type",
    "subject_market_participant_market_role_type_def",
    "type", "type_def",
    "process_type", "process_type_def",
    "market_agreement_type",
    "market_agreement_type_def",
    "ts_auction_mrid", "ts_auction_type",
    "ts_auction_type_def",
    "ts_auction_category",
    "ts_auction_category_def",
    "ts_object_aggregation",
    "ts_object_aggregation_def",
    "ts_flow_direction", "ts_flow_direction_def",
    "bid_ts_flow_direction", "bid_ts_flow_direction_def",
    "financial_price_direction", "financial_price_direction_def",
    "ts_business_type", "ts_business_type_def",
    "ts_standard_market_product_type",
    "ts_original_market_product_type",
    "bid_ts_standard_market_product_type",
    "ts_mkt_psr_type", "ts_mkt_psr_type_def",
    "ts_generating_unit_psr_type", "ts_generating_unit_psr_type_def",
    "ts_asset_psr_type", "ts_asset_psr_type_def",
    "ts_psr_type", "ts_psr_type_def",
    "ts_production_psr_type",
    "ts_production_psr_type_def",
    "created_date_time",
    "reason_code", "reason_text",
    "ts_reason_code", "ts_reason_text",
    "revision_number",
    "time_period_time_interval_start",
    "time_period_time_interval_end",
    "unavailability_time_interval_start",
    "unavailability_time_interval_end",
    "reserve_bid_period_time_interval_start",
    "reserve_bid_period_time_interval_end",
    "ts_resolution", "bid_ts_resolution",
    "ts_available_period_resolution",
    "ts_available_period_time_interval_start",
    "ts_available_period_time_interval_end",
    "ts_available_period_point_dt_start",
    "ts_time_interval_start",
    "ts_time_interval_end",
    "bid_ts_time_interval_start",
    "bid_ts_time_interval_end",
    "ts_implementation_date",
    "ts_mrid", "bid_ts_mrid", "bid_ts_auction_mrid",
    "ts_registered_resource_nominal_p",
    "ts_generating_unit_nominal_p",
    "ts_point", "bid_ts_point", "ts_point_dt_start",
    "bid_ts_point_dt_start",
    "ts_production_psr_nominal_p",
    "ts_point_quantity", "bid_ts_point_quantity",
    "ts_point_secondary_quantity",
    "ts_point_reason_code", "ts_point_reason_text",
    "ts_available_period_point_quantity",
    "ts_point_price", "ts_point_price_amount",
    "bid_ts_point_energy_price_amount",
    "imbalance_price_amount",
    "procurement_price_amount",
    "financial_price_amount",
    "ts_point_congestion_cost_price_amount",
    "ts_point_activation_price_amount",
    "ts_currency_unit_name",
    "bid_ts_currency_unit_name",
    "ts_price_measure_unit_name",
    "bid_ts_price_measure_unit_name",
    "ts_quantity_measure_unit_name",
    "bid_ts_quantity_measure_unit_name",
    "high_voltage_limit",
    "imbalance_price_category",
    "imbalance_price_category_def",
    "financial_price_descriptor_type",
    "financial_price_descriptor_type_def",
    "ts_classification_sequence_position",
    "constraint_ts_mrid",
    "constraint_ts_business_type",
    "constraint_ts_business_type_def",
    "constraint_ts_monitored_ptdf_domain_mrid",
    "constraint_ts_monitored_ptdf_domain_name",
    "constraint_ts_monitored_ptdf_domain_quantity",
    "constraint_ts_monitored_flow_based_study_domain_margin_quantity"
  )
  needed_cols <- base::intersect(
    x = needed_cols,
    y = names(result_tbl)
  )

  # check if any columns left to keep
  if (length(needed_cols)) {
    # filter on the needed columns
    result_tbl <- result_tbl |>
      select(all_of(needed_cols))

    # reorder the rows
    sort_cols <- base::intersect(
      x = c(
        "created_date_time", "ts_mrid",
        "ts_business_type", "ts_mkt_psr_type",
        "ts_time_interval_start",
        "ts_point_dt_start"
      ),
      y = names(result_tbl)
    )
    result_tbl <- arrange(
      result_tbl,
      across(all_of(sort_cols))
    )

    # return
    result_tbl
  } else {
    cli_abort("There is no interesting column in the result table!")
  }
}


#' @title
#' Number the time series of a paged answer continuously
#'
#' @description
#' ENTSO-E numbers the time series of every page from 1 again, so the same
#' `ts_mrid` would stand for different series. The ids of a page are shifted
#' by the highest id before it, unless they continue the numbering already.
#' When a page (a zip file) holds several documents, e.g. outages, their ids
#' belong to the documents and are left alone, as are ids which are not
#' numbers.
#'
#' @param tbls A list of tables, one for each element of `pages`.
#' @param pages The list of documents behind `tbls`. Its attribute `paged` is
#'   `TRUE` when they are the pages of one answer.
#'
#' @return `tbls` with the adjusted `ts_mrid` columns.
#'
#' @noRd
renumber_pages <- function(tbls, pages) {
  if (!isTRUE(attr(x = pages, which = "paged"))) return(tbls)
  one_doc_each <- pages |>
    vapply(
      FUN = \(page) {
        inherits(x = page, what = "xml_document") || length(page) == 1L
      },
      FUN.VALUE = logical(1L)
    ) |>
    all()
  if (!one_doc_each) return(tbls)
  last_id <- 0
  for (i in seq_along(tbls)) {
    ids <- tbls[[i]][["ts_mrid"]]
    if (!is.numeric(ids) || length(ids) == 0L || anyNA(ids)) next
    if (min(ids) <= last_id) ids <- ids + last_id
    tbls[[i]][["ts_mrid"]] <- ids
    last_id <- max(ids)
  }
  tbls
}


#' @title
#' extract the response from content list
#'
#' @param content A list with elements `result` and `error`, as returned by
#'   `api_req_safe()`.
#' @param tidy_output Logical. Passed through to `xml_to_table()`. If `TRUE`
#'   (the default), the result is in flat tidy format; if `FALSE`, time-series
#'   point columns are nested.
#' @param progress_bar_limit the minimum length of the XML list by which a
#'                           progress bar to be applied
#'
#' @return A tibble constructed from the XML content in `content$result`.
#'
#' @importFrom cli cli_progress_bar cli_progress_update cli_progress_done
#' @importFrom cli cli_abort
#' @importFrom dplyr bind_rows
#'
#' @noRd
extract_response <- function(
  content,
  tidy_output = TRUE,
  progress_bar_limit = 10L
) {
  # guard: check format
  is_in_format <- inherits(x = content, what = "list") &&
    length(content) == 2L && all(names(content) == c("result", "error"))
  if (!is_in_format) {
    cli_abort("The content is not in the required list format!")
  }

  # guard: check for error
  # extract the possible failure reason
  reason <- content$error
  if (!is.null(reason)) {
    cli_abort(escape_braces(reason$message))
  }

  # single xml_document — convert directly
  if (!inherits(x = content$result, what = "list")) {
    return(
      xml_to_table(xml_content = content$result, tidy_output = tidy_output)
    )
  }

  response_length <- length(content$result)
  if (response_length >= progress_bar_limit) {
    prb_envir <- parent.frame()
    cli_progress_bar(
      name = "processing xml list",
      total = response_length,
      .envir = prb_envir
    )
  }

  # list of xml results — convert each element and bind
  result_tbls <- content$result |>
    lapply(
      FUN = \(x) {
        if (response_length >= progress_bar_limit) {
          cli_progress_update(.envir = prb_envir)
        }
        if (is.null(x)) return(NULL)
        if (inherits(x = x, what = "list")) {
          all_doc <- x |>
            vapply(FUN = inherits, what = "xml_document", FUN.VALUE = TRUE) |>
            all()
          if (!all_doc) return(NULL)
          x |>
            lapply(FUN = xml_to_table, tidy_output = tidy_output) |>
            renumber_pages(pages = x) |>
            Filter(f = length) |>
            bind_rows()
        } else {
          xml_to_table(xml_content = x, tidy_output = tidy_output)
        }
      }
    )
  result_tbl <- result_tbls |>
    renumber_pages(pages = content$result) |>
    Filter(f = length) |>
    bind_rows()

  if (response_length >= progress_bar_limit) {
    cli_progress_done(.envir = prb_envir)
  }

  # return
  result_tbl
}


#' @title
#' Seconds to wait before retrying the API probe
#'
#' @description
#' The same random 5-15 second pause the data requests use between retries.
#' A separate function so that tests can replace it with 0.
#'
#' @return A single number of seconds.
#'
#' @importFrom stats runif
#'
#' @noRd
probe_backoff <- function() {
  runif(n = 1L, min = 5, max = 15)
}


#' @title
#' Check if the ENTSO-E API provider is reachable
#'
#' @description
#' Sends a probe request to the ENTSO-E Transparency Platform API and returns
#' `TRUE` if the server responds with HTTP 401 Unauthorized (meaning the
#' endpoint is up but the dummy token was rejected). Returns `FALSE` when there
#' is no internet connection or when the server is unreachable. Primarily
#' intended as an `@examplesIf` guard in package documentation.
#'
#' The probe is as patient as the package's data requests: it waits up to
#' 60 seconds for an answer and tries up to 3 times when the API answers
#' 503, 527 or 599 (its gateway's "connect timeout"), which happens while the
#' API is busy, or when the request times out or the connection drops.
#' Rejecting the dummy token can take 30-45 seconds on a busy day.
#' Its result is cached for the rest of the R session, per API address, so
#' that many examples or tests in a row cost only one probe. Use
#' `use_cache = FALSE` to probe again.
#'
#' @param api_scheme Character. URL scheme, default `"https://"`.
#' @param api_domain Character. API host, default `"web-api.tp.entsoe.eu/"`.
#' @param api_name   Character. API path prefix, default `"api?"`.
#' @param use_cache  Logical. If `TRUE` (default), reuse the result of an
#'   earlier probe of the same address in this session, and cache a new one.
#'   If `FALSE`, always probe and leave the cache unchanged.
#'
#' @return A single logical value.
#'
#' @examples
#' there_is_provider()
#'
#' @importFrom httr2 request req_user_agent req_timeout req_retry
#' @importFrom httr2 resp_status
#'
#' @export
there_is_provider <- function(
  api_scheme = .api_scheme, # nolint: object_usage_linter.
  api_domain = .api_domain, # nolint: object_usage_linter.
  api_name = .api_name, # nolint: object_usage_linter.
  use_cache = TRUE
) {
  url <- paste0(
    api_scheme, api_domain, api_name, "foo=bar&securityToken=baz"
  )
  if (isTRUE(use_cache) && exists(x = url, envir = provider_cache)) {
    return(get(x = url, envir = provider_cache))
  }
  # same timeout and retry policy as the data requests, so the probe does not
  # report "unreachable" when a real request would still succeed
  req <- url |>
    request() |>
    req_user_agent(string = user_agent_string) |>
    req_timeout(seconds = .req_timeout) |> # nolint: object_usage_linter.
    req_retry(
      max_tries = 3L,
      retry_on_failure = TRUE,
      is_transient = \(resp) {
        resp_status(resp) %in% .transient_status # nolint: object_usage_linter.
      },
      backoff = \(x) probe_backoff()
    )
  resp <- req_perform_safe(req = req)
  reachable <- !is.null(resp$error$resp) &&
    resp_status(resp$error$resp) == 401L
  if (isTRUE(use_cache)) {
    assign(x = url, value = reachable, envir = provider_cache)
  }
  reachable
}
