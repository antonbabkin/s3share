library(aws.s3)
library(jsonlite)
library(plumber)

inlineContentType <- function(key) {
    extension <- tolower(tools::file_ext(key))
    types <- c(
        txt = "text/plain; charset=utf-8",
        md = "text/plain; charset=utf-8",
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

s3PresignedGetUrl <- function(
    bucket,
    key,
    expires = 600,
    content_type = NULL,
    content_disposition = NULL
) {
    host <- Sys.getenv("AWS_S3_ENDPOINT")
    region <- Sys.getenv("AWS_DEFAULT_REGION")
    host <- paste0(region, ".", host)

    access_key <- Sys.getenv("AWS_ACCESS_KEY_ID")
    secret_key <- Sys.getenv("AWS_SECRET_ACCESS_KEY")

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

# Returns a list containing "user" and "groups" information 
# populated by incoming request data.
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


listObjects <- function() {
    objects <- aws.s3::get_bucket(
        bucket = Sys.getenv("S3_BUCKET"),
        base_url = Sys.getenv("AWS_S3_ENDPOINT"),
        use_https = TRUE,
        max = Inf
    )
    listing <- data.frame(
        key = vapply(objects, `[[`, character(1), "Key"),
        lastModified = vapply(objects, `[[`, character(1), "LastModified"),
        stringsAsFactors = FALSE
    )
    listing <- listing[order(listing$key), , drop = FALSE]
    rownames(listing) <- NULL
    listing
}

escapeHtml <- function(text) {
    text <- gsub("&", "&amp;", text, fixed = TRUE)
    text <- gsub("<", "&lt;", text, fixed = TRUE)
    text <- gsub(">", "&gt;", text, fixed = TRUE)
    text <- gsub('"', "&quot;", text, fixed = TRUE)
    gsub("'", "&#39;", text, fixed = TRUE)
}

#* @get /list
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
        rows <- if (nrow(objects)) {
            vapply(seq_len(nrow(objects)), function(index) {
                key <- objects$key[[index]]
                href <- paste0("download?key=", URLencode(key, reserved = TRUE))
                paste0(
                    "      <tr>",
                    "<td><a href=\"", escapeHtml(href), "\">",
                    escapeHtml(key), "</a></td>",
                    "<td><time class=\"local-time\" datetime=\"",
                    escapeHtml(objects$lastModified[[index]]), "\">",
                    escapeHtml(objects$lastModified[[index]]), "</time></td>",
                    "</tr>"
                )
            }, character(1), USE.NAMES = FALSE)
        } else {
            "      <tr><td colspan=\"2\"><em>No objects</em></td></tr>"
        }

        title <- paste0("S3 objects in bucket \"", Sys.getenv("S3_BUCKET"), "\"")

        paste(c(
            "<!doctype html>",
            "<html lang=\"en\">",
            "  <head>",
            "    <meta charset=\"utf-8\">",
            "    <meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">",
            "    <script>",
            "      document.addEventListener('DOMContentLoaded', function () {",
            "        document.querySelectorAll('time.local-time').forEach(function (element) {",
            "          const date = new Date(element.dateTime);",
            "          element.textContent = date.toLocaleString();",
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
            "    <table>",
            "      <thead><tr><th>Key</th><th>Modified</th></tr></thead>",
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

#* @get /download
function(key = "", res) {
    if (!nzchar(key) || nchar(key, type = "bytes") > 1024 ||
        grepl("[\\x00-\\x1f\\x7f]", key, perl = TRUE)) {
        res$status <- 400
        return(list(error = "A valid object key is required"))
    }

    content_type <- inlineContentType(key)

    tryCatch({
        # Warning: HTML and SVG can execute JavaScript. This risk is acceptable in this internal pilot project.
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

