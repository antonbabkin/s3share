library(aws.s3)
library(jsonlite)
library(plumber)


#* @get /
#* @serializer html
function(res) {
  readChar("README.html", file.info("README.html")$size, useBytes = TRUE)
}


# Map only browser-safe/intentional response types; everything else is downloaded.
inlineContentType <- function(key) {
    extension <- tolower(tools::file_ext(key))
    types <- c(
        txt = "text/plain; charset=utf-8",
        md = "text/plain; charset=utf-8",
        qmd = "text/plain; charset=utf-8",
        log = "text/plain; charset=utf-8",
        json = "application/json; charset=utf-8",
        html = "text/html; charset=utf-8",
        htm = "text/html; charset=utf-8",
        pdf = "application/pdf",
        png = "image/png",
        jpg = "image/jpeg",
        jpeg = "image/jpeg",
        gif = "image/gif",
        svg = "image/svg+xml"
    )

    if (!extension %in% names(types)) {
        return(NULL)
    }
    unname(types[[extension]])
}

# aws.s3 signs ordinary requests but does not expose a presigning helper.
# Construct SigV4 query authentication here; query parameters are signed.
s3PresignedGetUrl <- function(
    bucket,
    key,
    expires = 600,
    content_type = NULL,
    content_disposition = NULL
) {
    # This provider's signing endpoint prefixes the AWS-style region value.
    host <- Sys.getenv("AWS_S3_ENDPOINT")
    region <- Sys.getenv("AWS_DEFAULT_REGION")
    host <- paste0(region, ".", host)

    access_key <- Sys.getenv("AWS_ACCESS_KEY_ID")
    secret_key <- Sys.getenv("AWS_SECRET_ACCESS_KEY")

    # Encode key segments separately so slashes retain their S3 path meaning.
    encoded_key <- paste(vapply(
        strsplit(key, "/", fixed = TRUE)[[1]],
        URLencode,
        character(1),
        reserved = TRUE
    ), collapse = "/")

    canonical_path <- paste0("/", URLencode(bucket, reserved = TRUE), "/", encoded_key)


    datetime <- format(Sys.time(), "%Y%m%dT%H%M%SZ", tz = "UTC")
    date <- substr(datetime, 1, 8)
    credential <- paste(access_key, date, region, "s3", "aws4_request", sep = "/")
    query <- c(
        `X-Amz-Algorithm` = "AWS4-HMAC-SHA256",
        `X-Amz-Credential` = credential,
        `X-Amz-Date` = datetime,
        `X-Amz-Expires` = as.character(expires),
        `X-Amz-SignedHeaders` = "host"
    )
    if (!is.null(content_type)) {
        query <- c(query, `response-content-type` = content_type)
    }
    if (!is.null(content_disposition)) {
        query <- c(query, `response-content-disposition` = content_disposition)
    }

    encode_pair <- function(name) {
        paste0(
            URLencode(name, reserved = TRUE),
            "=",
            URLencode(unname(query[[name]]), reserved = TRUE)
        )
    }
    # SigV4 requires lexical query ordering; preserve that in both signing and URL.
    query <- query[sort(names(query), method = "radix")]
    canonical_query <- paste(vapply(names(query), encode_pair, character(1)), collapse = "&")
    canonical_request <- paste(
        "GET",
        canonical_path,
        canonical_query,
        paste0("host:", host, "\n"),
        "host",
        "UNSIGNED-PAYLOAD",
        sep = "\n"
    )
    request_hash <- digest::digest(
        canonical_request,
        algo = "sha256",
        serialize = FALSE
    )
    string_to_sign <- paste(
        "AWS4-HMAC-SHA256",
        datetime,
        paste(date, region, "s3", "aws4_request", sep = "/"),
        request_hash,
        sep = "\n"
    )
    signature <- aws.signature::signature_v4(
        secret = secret_key,
        date = date,
        region = region,
        service = "s3",
        string_to_sign = string_to_sign
    )

    paste0(
        "https://", host, canonical_path, "?",
        canonical_query, "&X-Amz-Signature=", signature
    )
}

# Posit Connect injects authenticated user metadata into this trusted header.
getUserMetadata <- function(req) {
    rawUserData <- req[["HTTP_RSTUDIO_CONNECT_CREDENTIALS"]]
    if (!is.null(rawUserData)) {
        jsonlite::fromJSON(rawUserData)
    } else {
        list()
    }
}

#* @get /hello
function(req, res) {
    user <- getUserMetadata(req)
    username <- user[["user"]]
    if (!is.null(username)) {
        return(list(message = paste0("So nice to see you, ", username, ".")))
    } else {
        return(list(message = paste0("Howdy, stranger.")))
    }
}


objectIsPublic <- function(key) {
    acl <- aws.s3::get_acl(
        object = key,
        bucket = Sys.getenv("S3_BUCKET"),
        base_url = Sys.getenv("AWS_S3_ENDPOINT"),
        use_https = TRUE
    )
    document <- xml2::read_xml(acl)
    grants <- xml2::xml_find_all(document, "//*[local-name()='Grant']")
    any(vapply(grants, function(grant) {
        uri <- xml2::xml_text(xml2::xml_find_first(grant, ".//*[local-name()='URI']"))
        permission <- xml2::xml_text(xml2::xml_find_first(
            grant,
            ".//*[local-name()='Permission']"
        ))
        grepl("/AllUsers$", uri, ignore.case = TRUE) &&
            identical(permission, "READ")
    }, logical(1)))
}

publicObjectUrl <- function(key) {
    encoded_key <- paste(vapply(
        strsplit(key, "/", fixed = TRUE)[[1]],
        URLencode,
        character(1),
        reserved = TRUE
    ), collapse = "/")
    paste0(
        "https://", Sys.getenv("AWS_DEFAULT_REGION"), ".",
        Sys.getenv("AWS_S3_ENDPOINT"), "/",
        URLencode(Sys.getenv("S3_BUCKET"), reserved = TRUE), "/",
        encoded_key
    )
}

# Shared listing data for both JSON and HTML presentations.
listObjects <- function() {
    objects <- aws.s3::get_bucket(
        bucket = Sys.getenv("S3_BUCKET"),
        base_url = Sys.getenv("AWS_S3_ENDPOINT"),
        use_https = TRUE,
        max = Inf
    )
    listing <- data.frame(
        key = vapply(objects, `[[`, character(1), "Key"),
        size = vapply(objects, `[[`, numeric(1), "Size"),
        lastModified = vapply(objects, `[[`, character(1), "LastModified"),
        public = vapply(objects, function(object) objectIsPublic(object[["Key"]]), logical(1)),
        stringsAsFactors = FALSE
    )
    listing <- listing[order(listing$key), , drop = FALSE]
    rownames(listing) <- NULL
    listing
}

formatBytes <- function(bytes) {
    units <- c("B", "KB", "MB", "GB", "TB")
    exponent <- min(floor(log(max(bytes, 1), 1000)), length(units) - 1)
    value <- bytes / 1000^exponent
    formatted <- if (exponent == 0) {
        format(value, scientific = FALSE, trim = TRUE)
    } else {
        format(round(value, 2), scientific = FALSE, trim = TRUE, nsmall = 0)
    }
    paste0(formatted, " ", units[[exponent + 1]])
}

escapeHtml <- function(text) {
    text <- gsub("&", "&amp;", text, fixed = TRUE)
    text <- gsub("<", "&lt;", text, fixed = TRUE)
    text <- gsub(">", "&gt;", text, fixed = TRUE)
    text <- gsub('"', "&quot;", text, fixed = TRUE)
    gsub("'", "&#39;", text, fixed = TRUE)
}

#* @get /api/list
#* @serializer json
function(res) {
    tryCatch({
        list(objects = listObjects())
    }, error = function(error) {
        res$status <- 502
        list(error = "Unable to list S3 objects")
    })
}

#* @get /browse
#* @serializer html
function(res) {
    tryCatch({
        objects <- listObjects()
        # The page intentionally has no template engine; keys are escaped at insertion.
        rows <- if (nrow(objects)) {
            vapply(seq_len(nrow(objects)), function(index) {
                key <- objects$key[[index]]
                href <- paste0("api/download?key=", URLencode(key, reserved = TRUE))
                public_link <- if (isTRUE(objects$public[[index]])) {
                    paste0(
                        "<a href=\"", escapeHtml(publicObjectUrl(key)), "\">Link</a>"
                    )
                } else {
                    ""
                }
                paste0(
                    "      <tr>",
                    "<td><a href=\"", escapeHtml(href), "\">",
                    escapeHtml(key), "</a></td>",
                    "<td data-bytes=\"", objects$size[[index]], "\">",
                    formatBytes(objects$size[[index]]), "</td>",
                    "<td><time class=\"local-time\" datetime=\"",
                    escapeHtml(objects$lastModified[[index]]), "\">",
                    escapeHtml(objects$lastModified[[index]]), "</time></td>",
                    "<td data-public=\"", as.integer(objects$public[[index]]), "\">",
                    public_link, "</td>",
                    "</tr>"
                )
            }, character(1), USE.NAMES = FALSE)
        } else {
            "      <tr><td colspan=\"4\"><em>No objects</em></td></tr>"
        }

        title <- paste0("S3 objects in bucket \"", Sys.getenv("S3_BUCKET"), "\"")

        paste(c(
            "<!doctype html>",
            "<html lang=\"en\">",
            "  <head>",
            "    <meta charset=\"utf-8\">",
            "    <meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">",
            "    <style>",
            "      table { border-collapse: collapse; }",
            "      th, td { border: 1px solid #ddd; padding: 0.4rem 0.6rem; }",
            "      th button { background: none; border: 0; padding: 0; font: inherit; cursor: pointer; }",
            "      th[data-sort-direction]::after { margin-left: 0.35rem; content: var(--sort-indicator); }",
            "      th[data-sort-direction='ascending'] { --sort-indicator: '▲'; }",
            "      th[data-sort-direction='descending'] { --sort-indicator: '▼'; }",
            "    </style>",
            "    <script>",
            "      document.addEventListener('DOMContentLoaded', function () {",
            "        document.querySelectorAll('time.local-time').forEach(function (element) {",
            "          element.textContent = new Date(element.dateTime).toLocaleString();",
            "        });",
            "",
            "        const table = document.querySelector('table.sortable');",
            "        const headers = table.querySelectorAll('th[data-column]');",
            "        headers.forEach(function (header) {",
            "          header.querySelector('button').addEventListener('click', function () {",
            "            const column = Number(header.dataset.column);",
            "            const direction = header.dataset.sortDirection === 'ascending' ? 'descending' : 'ascending';",
            "            const rows = Array.from(table.tBodies[0].rows);",
            "            rows.sort(function (left, right) {",
            "              const leftCell = left.cells[column];",
            "              const rightCell = right.cells[column];",
            "              let leftValue = leftCell.textContent.trim();",
            "              let rightValue = rightCell.textContent.trim();",
            "              if (column === 1) { leftValue = Number(leftCell.dataset.bytes); rightValue = Number(rightCell.dataset.bytes); }",
            "              if (column === 2) { leftValue = Date.parse(leftCell.querySelector('time').dateTime); rightValue = Date.parse(rightCell.querySelector('time').dateTime); }",
            "              if (column === 3) { leftValue = Number(leftCell.dataset.public); rightValue = Number(rightCell.dataset.public); }",
            "              // Size/public use numeric attributes; dates use ISO datetime for numeric sorting.",
            "              const comparison = column === 0 ? leftValue.localeCompare(rightValue) : leftValue - rightValue;",
            "              return direction === 'ascending' ? comparison : -comparison;",
            "            });",
            "            rows.forEach(function (row) { table.tBodies[0].appendChild(row); });",
            "            headers.forEach(function (candidate) {",
            "              candidate.removeAttribute('data-sort-direction');",
            "              candidate.removeAttribute('aria-sort');",
            "            });",
            "            header.dataset.sortDirection = direction;",
            "            header.setAttribute('aria-sort', direction);",
            "          });",
            "        });",
            "      });",
            "    </script>",
            "    <title>",
            title,
            "    </title>",
            "  </head>",
            "  <body>",
            "    <h1>",
            title,
            "    </h1>",
            "    <p><a href=\"upload\"><button type=\"button\">Upload new file</button></a> <a href=\"./\"><button type=\"button\">How to use</button></a></p>",
            "    <table class=\"sortable\">",
            "      <thead><tr>",
            "        <th data-column=\"0\" data-sort-direction=\"ascending\" aria-sort=\"ascending\"><button type=\"button\">Key</button></th>",
            "        <th data-column=\"1\"><button type=\"button\">Size</button></th>",
            "        <th data-column=\"2\"><button type=\"button\">Modified</button></th>",
            "        <th data-column=\"3\"><button type=\"button\">Public</button></th>",
            "      </tr></thead>",
            "      <tbody>",
            rows,
            "      </tbody>",
            "    </table>",
            "  </body>",
            "</html>"
        ), collapse = "\n")
    }, error = function(error) {
        res$status <- 502
        res$setHeader("Content-Type", "text/plain; charset=utf-8")
        "Unable to list S3 objects"
    })
}

# S3 keys are flat names: prefixes are allowed, but filesystem-style paths are not.
validateObjectKey <- function(key) {
    if (!nzchar(key) || nchar(key, type = "bytes") > 1024 ||
        startsWith(key, "/") ||
        grepl("[\\x00-\\x1f\\x7f]", key, perl = TRUE)) {
        stop("A valid object key is required")
    }
    key
}

# Plumber multipart parsing provides file bytes plus the browser-supplied filename.
uploadObject <- function(file_part, requested_key = NULL, public = FALSE) {
    if (is.null(file_part) || is.null(file_part$value) ||
        length(file_part$value) == 0L) {
        stop("A file is required")
    }

    max_bytes <- 100 * 1024^2
    byte_size <- length(file_part$value)
    if (byte_size > max_bytes) {
        stop("File exceeds the 100 MB limit")
    }

    original_name <- file_part$filename
    if (is.null(original_name) || !nzchar(original_name)) {
        stop("The uploaded file must have a filename")
    }
    original_name <- basename(original_name)

    key <- if (is.null(requested_key) || !nzchar(requested_key)) {
        original_name
    } else {
        requested_key
    }
    key <- validateObjectKey(key)

    s3_args <- list(
        base_url = Sys.getenv("AWS_S3_ENDPOINT"),
        use_https = TRUE
    )
    # A missing object is expected; muffle only aws.s3's exact 404 message.
    exists <- withCallingHandlers(
        do.call(aws.s3::object_exists, c(list(
            object = key,
            bucket = Sys.getenv("S3_BUCKET")
        ), s3_args)),
        message = function(message) {
            if (identical(
                trimws(conditionMessage(message)),
                "Client error: (404) Not Found"
            )) {
                invokeRestart("muffleMessage")
            }
        }
    )
    if (isTRUE(exists)) {
        stop(paste("Object already exists:", key))
    }

    # aws.s3 0.3.22 uses a named file argument for a binary, single-PUT upload.
    temp_file <- tempfile("s3-upload-")
    on.exit(unlink(temp_file), add = TRUE)
    writeBin(file_part$value, temp_file)

    upload_args <- list(
        file = temp_file,
        object = key,
        bucket = Sys.getenv("S3_BUCKET"),
        multipart = FALSE
    )
    if (isTRUE(public)) {
        upload_args$acl <- "public-read"
    }
    uploaded <- do.call(aws.s3::put_object, c(upload_args, s3_args))
    if (!isTRUE(uploaded)) {
        stop("S3 did not confirm the upload")
    }

    list(
        key = key,
        byteSize = byte_size,
        lastModified = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
        public = isTRUE(public)
    )
}

# Non-file multipart fields arrive as raw vectors and need explicit decoding.
multipartFlag <- function(part) {
    value <- multipartText(part)
    !is.null(value) && tolower(value) %in% c("1", "true", "yes", "on")
}

multipartText <- function(part) {
    if (is.null(part) || is.null(part$value)) {
        return(NULL)
    }
    rawToChar(part$value)
}

#* @post /api/upload
#* @serializer json
function(req, res) {
    tryCatch({
        uploadObject(
            file_part = req$body$file,
            requested_key = multipartText(req$body$key),
            public = multipartFlag(req$body$public)
        )
    }, error = function(error) {
        message <- conditionMessage(error)
        if (grepl("already exists", message, fixed = TRUE)) {
            res$status <- 409
        } else if (grepl("100 MB", message, fixed = TRUE)) {
            res$status <- 413
        } else {
            res$status <- 400
        }
        list(error = message)
    })
}

#* @get /upload
#* @serializer html
function() {
    paste(c(
        "<!doctype html>",
        "<html lang=\"en\">",
        "  <head>",
        "    <meta charset=\"utf-8\">",
        "    <meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">",
        "    <title>Upload S3 object</title>",
        "  </head>",
        "  <body>",
        "    <h1>Upload S3 object</h1>",
        "    <form method=\"post\" action=\"upload\" enctype=\"multipart/form-data\">",
        "      <p><label>File: <input type=\"file\" name=\"file\" required></label></p>",
        "      <p><label>Object key (optional): <input type=\"text\" name=\"key\"></label></p>",
        "      <p><label><input type=\"checkbox\" name=\"public\" value=\"true\"> Make public</label></p>",
        "      <button type=\"submit\">Upload</button>",
        "    </form>",
        "  </body>",
        "</html>"
    ), collapse = "\n")
}

#* @post /upload
function(req, res) {
    tryCatch({
        uploadObject(
            file_part = req$body$file,
            requested_key = multipartText(req$body$key),
            public = multipartFlag(req$body$public)
        )
        res$status <- 303
        res$setHeader("Location", "browse")
        res$body <- ""
        res
    }, error = function(error) {
        res$status <- 400
        paste0("Upload failed: ", conditionMessage(error))
    })
}

#* @get /api/download
function(key = "", res) {
    validation_error <- tryCatch({
        key <- validateObjectKey(key)
        NULL
    }, error = identity)
    if (!is.null(validation_error)) {
        res$status <- 400
        return(list(error = conditionMessage(validation_error)))
    }

    content_type <- inlineContentType(key)

    tryCatch({
        # The presigned URL overrides S3 response metadata; HTML/SVG may execute JavaScript.
        # This pilot accepts that risk; future hardening can force those types to download.
        # More secure options: separating an untrusted-object origin, sanitizing, or forcing downloads.
        res$status <- 302
        res$setHeader("Location", s3PresignedGetUrl(
            bucket = Sys.getenv("S3_BUCKET"),
            key = key,
            content_type = content_type,
            content_disposition = if (!is.null(content_type)) "inline" else "attachment"
        ))
        res$body <- ""
        res
    }, error = function(error) {
        res$status <- 500
        list(error = "Unable to create download URL")
    })
}

