# S3 Share

S3 Share provides a browser and command-line interface for listing, downloading, and uploading files to a shared S3-compatible storage bucket. Storage credentials remain on the server; users interact only with the published application.

## Use in a browser

Open the published application and use these pages:

- **Browse files:** `APP_URL/browse` [link](browse)
- **Upload a file:** `APP_URL/upload` [link](upload)

The browse page shows each object's key, size, modification time, and whether it is public. Click a key to download it. The table headings can be used to sort the listing.

To upload, choose a file and optionally enter an object key. A key may include folder-like prefixes, for example `project-a/results.csv`. If the key is blank, the original filename is used. Files up to 100 MiB are supported.

Existing objects cannot be overwritten. Choose a different key or remove the existing object through an authorized storage administration process.

The **Make public** option grants anonymous read access to the uploaded object. Use it only when the file is intended to be publicly accessible.

## Use from R, curl, or another client

Replace `APP_URL` below with the published application URL. If the deployment requires Posit Connect authentication, the client must also provide the appropriate session or access credentials.

### List objects

Terminal:

```bash
curl "APP_URL/api/list"
```

R:

```r
library(httr2)

request("APP_URL/api/list") |>
  req_perform() |>
  resp_body_json()
```

### Download an object

Terminal:

```bash
curl -L -G \
  --data-urlencode 'key=project-a/results.csv' \
  "APP_URL/api/download" \
  --output results.csv
```

R:

```r
library(httr2)

request("APP_URL/api/download") |>
  req_url_query(key = "project-a/results.csv") |>
  req_perform(path = "results.csv")
```

The download endpoint redirects to a presigned storage URL that is valid for ten minutes. Keep `-L` so curl follows the redirect.

### Upload a file

Terminal:

```bash
curl -F 'file=@results.csv' \
  -F 'key=project-a/results.csv' \
  "APP_URL/api/upload"
```

R:

```r
library(httr2)

response <- request("APP_URL/api/upload") |>
  req_body_multipart(
    file = curl::form_file("results.csv"),
    key = "project-a/results.csv"
  ) |>
  req_perform()

resp_body_json(response)
```

To make the object publicly readable, include `-F 'public=true'` in `curl` or `public = "true"` in `req_body_multipart()`.


## Important behavior

- An object key is required to be non-empty, no more than 1024 bytes, and must not begin with `/` or contain control characters.
- Uploads are rejected when an object with the same key already exists.
- The browser upload currently supports files up to 100 MiB; larger or resumable uploads are not available.
- The service does not provide delete, replace, search, versioning, or object-management operations.
- Files shown inline in the browser include plain text (`.txt`, `.md`, `.qmd`, `.log`), JSON, HTML (`.html`, `.htm`), PDF, and images (`.png`, `.jpg`, `.jpeg`, `.gif`, `.svg`). Active content in HTML or SVG can execute in the viewer's browser, so upload and open untrusted files with care.
