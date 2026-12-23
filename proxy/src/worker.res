type headers
type response
type request
type searchParams

type env = {
  @as("ALLOWED_ORIGIN") allowedOrigin: option<string>,
  @as("ALLOWED_TARGETS") allowedTargets: option<string>,
}

type fetchInit = {
  method: string,
  headers: headers,
  redirect: string,
  body?: Nullable.t<string>,
}

@new external makeHeaders: unit => headers = "Headers"
@new external makeHeadersFrom: headers => headers = "Headers"
@send external setHeader: (headers, string, string) => unit = "set"
@send external deleteHeader: (headers, string) => unit = "delete"
@send external entries: headers => array<(string, string)> = "entries"

@get external getMethod: request => string = "method"
@get external getUrl: request => string = "url"
@get external getHeaders: request => headers = "headers"
@send external getBodyText: request => promise<string> = "text"

type responseInit = {
  status: int,
  statusText?: string,
  headers: headers,
}

@new external makeResponse: (Nullable.t<string>, responseInit) => response = "Response"
@get external getStatus: response => int = "status"
@get external getStatusText: response => string = "statusText"
@get external getResHeaders: response => headers = "headers"
@send external getResText: response => promise<string> = "text"

@val external fetchUrl: (string, fetchInit) => promise<response> = "fetch"

type urlObj
@new external makeUrl: string => urlObj = "URL"
@get external getProtocol: urlObj => string = "protocol"
@get external getHref: urlObj => string = "href"
@get external getSearchParams: urlObj => searchParams = "searchParams"
@send external getParam: (searchParams, string) => Nullable.t<string> = "get"

let buildCorsHeaders = (origin: string): headers => {
  let h = makeHeaders()
  setHeader(h, "Access-Control-Allow-Origin", origin)
  setHeader(h, "Access-Control-Allow-Methods", "GET, HEAD, PUT, DELETE, OPTIONS, PROPFIND, MKCOL")
  setHeader(h, "Access-Control-Allow-Headers", "Authorization, Content-Type, Depth, If-Match, If-None-Match")
  setHeader(h, "Access-Control-Expose-Headers", "ETag")
  setHeader(h, "Vary", "Origin")
  h
}

let copyHeadersWithCors = (upstream: headers, cors: headers): headers => {
  let out = makeHeadersFrom(upstream)
  entries(cors)->Array.forEach(((k, v)) => setHeader(out, k, v))
  out
}

let handler = async (req: request, env: env): response => {
  let allowedOrigin = env.allowedOrigin->Option.getOr("https://www.mmdbalkhi.ir")
  let corsHeaders = buildCorsHeaders(allowedOrigin)
  let method = getMethod(req)

  if method === "OPTIONS" {
    makeResponse(Nullable.null, {status: 204, headers: corsHeaders})
  } else {
    let parsedReq = makeUrl(getUrl(req))
    let params = getSearchParams(parsedReq)
    switch getParam(params, "target")->Nullable.toOption {
    | None =>
      makeResponse(Nullable.value("Missing target parameter"), {status: 400, headers: corsHeaders})
    | Some(targetStr) =>
      let allowedPrefixes =
        env.allowedTargets
        ->Option.getOr("")
        ->String.split(",")
        ->Array.map(String.trim)
        ->Array.filter(s => String.length(s) > 0)

      let targetUrl = makeUrl(targetStr)
      if getProtocol(targetUrl) !== "https:" {
        makeResponse(
          Nullable.value("Only HTTPS targets are allowed"),
          {status: 400, headers: corsHeaders},
        )
      } else if !(allowedPrefixes->Array.some(p => String.startsWith(getHref(targetUrl), ~prefix=p))) {
        makeResponse(
          Nullable.value("Target is not allowed"),
          {status: 403, headers: corsHeaders},
        )
      } else {
        let forwardHeaders = makeHeadersFrom(getHeaders(req))
        deleteHeader(forwardHeaders, "host")
        deleteHeader(forwardHeaders, "origin")
        deleteHeader(forwardHeaders, "referer")

        let init: fetchInit = if method === "GET" || method === "HEAD" {
          {method, headers: forwardHeaders, redirect: "manual"}
        } else {
          let body = await getBodyText(req)
          {method, headers: forwardHeaders, redirect: "manual", body: Nullable.value(body)}
        }

        let upstreamRes = await fetchUrl(getHref(targetUrl), init)
        let resBody = await getResText(upstreamRes)
        let mergedHeaders = copyHeadersWithCors(getResHeaders(upstreamRes), corsHeaders)

        makeResponse(
          Nullable.value(resBody),
          {
            status: getStatus(upstreamRes),
            statusText: getStatusText(upstreamRes),
            headers: mergedHeaders,
          },
        )
      }
    }
  }
}

let fetch = handler
