package grit.models

import java.net.http.{HttpClient, HttpRequest}
import java.net.{InetSocketAddress, URI}
import java.nio.charset.StandardCharsets.UTF_8

import grit.core.provider.ProviderError

import com.sun.net.httpserver.HttpServer
import utest.*

/** What a streamed call whose connection is lost comes back as, over a loopback HTTP server. */
object ProviderHttpTests extends TestSuite {

  /** `body` with a server on a loopback port that answers 200, promises `promised` bytes,
    * sends `sent` and closes the connection.
    */
  private def cutting[A](promised: Long, sent: String)(body: Int => A): A = {
    val http = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0)
    http.createContext(
      "/",
      exchange => {
        exchange.sendResponseHeaders(200, promised)
        exchange.getResponseBody.write(sent.getBytes(UTF_8))
        exchange.getResponseBody.flush()
        exchange.getHttpContext.getServer.stop(0)
      }
    )
    http.start()
    try body(http.getAddress.getPort)
    finally http.stop(0)
  }

  val tests = Tests {
    test(
      "a stream whose connection closes while its lines are read is Unavailable, so it is asked again"
    ) {
      cutting(promised = 10_000, sent = "event: message_start\ndata: {}\n\n") { port =>
        ProviderHttp
          .stream(
            HttpClient.newHttpClient(),
            HttpRequest.newBuilder(URI.create(s"http://127.0.0.1:$port/")).build(),
            lines => { lines.foreach(_ => ()); Right(ujson.Null) },
            _ => Left(ProviderError.Refused("read past a cut stream")),
            (status, _) => ProviderError.Refused(s"HTTP $status")
          )
          .left
          .map {
            case ProviderError.Unavailable(cause) => Some(cause.takeWhile(_ != ':'))
            case _ => None
          } ==> Left(Some("UncheckedIOException"))
      }
    }
  }
}
