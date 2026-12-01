library(aws.s3)
library(jsonlite)
library(plumber)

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


#* @get /list
#* @serializer json
function(res) {

    tryCatch({
        endpoint <- sub("/+$", "", Sys.getenv("AWS_S3_ENDPOINT"))
        if (!nzchar(endpoint) || grepl("[:/]", endpoint)) {
            stop("AWS_S3_ENDPOINT must be a hostname without a scheme or path")
        }
        objects <- aws.s3::get_bucket(
            bucket = Sys.getenv("S3_BUCKET"),
            base_url = endpoint,
            use_https = TRUE
        )
        list(keys = vapply(objects, `[[`, character(1), "Key"))
    }, error = function(error) {
        res$status <- 502
        list(error = "Unable to list S3 objects")
    })
}

#* @get /download-readme
function(res) {
    tryCatch({
        res$status <- 302
        res$setHeader("Location", s3PresignedGetUrl(
            bucket = Sys.getenv("S3_BUCKET"),
            key = "README.md",
            content_type = "text/plain; charset=utf-8",
            content_disposition = "inline; filename=README.md"
        ))
        res$body <- ""
        res
    }, error = function(error) {
        res$status <- 500
        list(error = "Unable to create download URL")
    })
}

