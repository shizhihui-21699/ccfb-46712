package transposer.http

import com.sun.net.httpserver.{HttpExchange, HttpHandler, HttpServer}
import transposer.{Protocol, Transposer}

import java.net.InetSocketAddress
import java.nio.charset.StandardCharsets

/**
 * Minimal HTTP demo server on the JDK built-in httpserver — no framework dependency.
 *
 * Routes:
 *   GET  /health                -> liveness probe
 *   GET  /instruments           -> instrument registry with transpositions/ranges
 *   POST /transpose             -> run the transposition engine
 *   GET  /                      -> short usage note
 */
object PartServer:
  private val JsonContentType = "application/json; charset=utf-8"

  def start(port: Int): HttpServer =
    val server = HttpServer.create(new InetSocketAddress(port), 0)
    server.createContext("/", new RootHandler)
    server.createContext("/health", exchange => respond(exchange, 200, JsonContentType, """{"status":"ok"}"""))
    server.createContext("/instruments", exchange =>
      exchange.getRequestMethod match
        case "GET" => respond(exchange, 200, JsonContentType, Protocol.encodeInstrumentList())
        case other => methodNotAllowed(exchange, other)
    )
    server.createContext("/transpose", new TransposeHandler)
    server.setExecutor(java.util.concurrent.Executors.newFixedThreadPool(8))
    server.start()
    server

  private class RootHandler extends HttpHandler:
    def handle(exchange: HttpExchange): Unit =
      exchange.getRequestMethod match
        case "GET" if exchange.getRequestURI.getPath == "/" =>
          val help =
            """|{
               |  "service": "part-transposer",
               |  "routes": {
               |    "GET /instruments": "list transposing instruments and written ranges",
               |    "POST /transpose": "body: {key, events, instruments?, spelling?, fitOctaves?}"
               |  }
               |}""".stripMargin
          respond(exchange, 200, JsonContentType, help)
        case "OPTIONS" => respond(exchange, 204, JsonContentType, "")
        case _ => respond(exchange, 404, JsonContentType, Protocol.encodeError("not found"))

  private class TransposeHandler extends HttpHandler:
    def handle(exchange: HttpExchange): Unit =
      exchange.getRequestMethod match
        case "OPTIONS" => respond(exchange, 204, JsonContentType, "")
        case "POST" =>
          val body = readBody(exchange)
          val response = Protocol.decodeRequest(body) match
            case Left(err) =>
              (400, Protocol.encodeError(err))
            case Right(req) =>
              val parts = req.instruments.map(i =>
                Transposer.transpose(req.concertKey, req.events, i, req.options))
              (200, Protocol.encodeParts(parts, req))
          respond(exchange, response._1, JsonContentType, response._2)
        case other => methodNotAllowed(exchange, other)

  private def methodNotAllowed(exchange: HttpExchange, method: String): Unit =
    exchange.getResponseHeaders.add("Allow", "GET, POST, OPTIONS")
    respond(exchange, 405, JsonContentType, Protocol.encodeError(s"method $method not allowed"))

  private def readBody(exchange: HttpExchange): String =
    val bytes = exchange.getRequestBody.readAllBytes()
    new String(bytes, StandardCharsets.UTF_8)

  private def respond(exchange: HttpExchange, status: Int, contentType: String, body: String): Unit =
    val payload = body.getBytes(StandardCharsets.UTF_8)
    val headers = exchange.getResponseHeaders
    headers.set("Content-Type", contentType)
    headers.set("Access-Control-Allow-Origin", "*")
    headers.set("Access-Control-Allow-Methods", "GET, POST, OPTIONS")
    headers.set("Access-Control-Allow-Headers", "Content-Type")
    exchange.sendResponseHeaders(status, payload.length)
    val os = exchange.getResponseBody
    try os.write(payload)
    finally os.close()
