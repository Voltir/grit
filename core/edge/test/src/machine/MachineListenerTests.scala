package grit.edge.machine

import java.io.InputStream
import java.net.Socket
import java.nio.charset.StandardCharsets.{ISO_8859_1, UTF_8}
import java.time.Instant

import scala.concurrent.duration.*

import grit.core.clock.Clock
import grit.core.either.Got.got
import grit.core.host.{
  AbsPath,
  Admission,
  Admissions,
  Allocatable,
  Amount,
  CapacityHolder,
  CapacityName,
  CapacityStanding,
  InMemoryAdmissions,
  MachineName,
  NotAdmitted,
  ResourceRequest,
  ResourceRequests
}
import grit.core.place.Directory
import grit.edge.http.{Listen, Listener}

import utest.*

/** [[MachineListener]] over a real loopback socket and [[InMemoryAdmissions]], its beat 50 ms. */
object MachineListenerTests extends TestSuite {

  private val Token = "t0ken-for-the-machine-listener-tests"
  private val build = got(CapacityName.of("build"))
  private val allocatable =
    got(Allocatable.of(got(Amount.of("4Gi", "4")), Map(build -> got(Amount.of("2Gi", "2")))))
  private val Requests = got(ResourceRequests.read("build 2Gi 2 ./mill\nbig 64Gi 8 hog\n"))
  private val Checkout = "/work/repo"
  private val Broken = "/work/broken"

  private val requestsAt: AbsPath -> Either[String, ResourceRequests] = dir =>
    if (AbsPath.value(dir) == Broken) Left(s"`$Broken/.grit/requests`, line 1: no amount")
    else Right(Requests)

  private def listening(admissions: Admissions^): Listener^ =
    got(
      MachineListener
        .opened(
          got(Listen.parse("127.0.0.1:0")),
          admissions,
          MachineName.Local,
          requestsAt,
          _.replace("sekret", "[redacted]"),
          Token,
          Clock.system(),
          _ => (),
          50.millis
        )
        .left
        .map(_.toString)
    )

  private def connected(l: Listener^): Socket = {
    val s = new Socket("127.0.0.1", l.at.port)
    s.setSoTimeout(3000)
    s
  }

  private def admit(
      socket: Socket,
      argv: Vector[String],
      v: Int = 1,
      dir: String = Checkout
  ): Unit = {
    val body = ujson.write(ujson.Obj("v" -> v, "dir" -> dir, "argv" -> argv))
    val bytes = body.getBytes(UTF_8)
    val out = socket.getOutputStream
    out.write(
      ("POST /command/machine_admit HTTP/1.1\r\nHost: 127.0.0.1\r\n" +
        s"Authorization: Bearer $Token\r\nContent-Type: application/json\r\n" +
        s"Content-Length: ${bytes.length}\r\n\r\n").getBytes(ISO_8859_1)
    )
    out.write(bytes)
  }

  /** A response's status, read up to the blank line ending its head. */
  private def status(in: InputStream): Int = {
    val head = new StringBuilder
    while (!head.endsWith("\r\n\r\n")) {
      val b = in.read()
      if (b < 0) throw new java.lang.AssertionError(s"the response ended in its head: $head")
      head.append(b.toChar)
    }
    head.toString.split(' ')(1).toInt
  }

  /** A held response's lines, read a chunk at a time; `None` once it has ended. */
  private final class Held(in: InputStream) {
    private val left: java.util.concurrent.atomic.AtomicReference[Vector[String]] =
      new java.util.concurrent.atomic.AtomicReference(Vector.empty[String])
    private val ended = new java.util.concurrent.atomic.AtomicBoolean(false)
    private def crlf(): String = {
      val got = new StringBuilder
      while (!got.endsWith("\r\n")) {
        val b = in.read()
        if (b < 0) throw new java.lang.AssertionError(s"the response ended in a chunk: $got")
        got.append(b.toChar)
      }
      got.dropRight(2).toString
    }
    def next(): Option[String] = {
      while (left.get.isEmpty && !ended.get) {
        val size = Integer.parseInt(crlf().trim, 16)
        val text = new String(in.readNBytes(size), UTF_8)
        val _ = crlf()
        if (size == 0) ended.set(true) else left.set(text.split('\n').toVector.filter(_.nonEmpty))
      }
      val line = left.get.headOption
      left.set(left.get.drop(1))
      line
    }
    def all(): Vector[String] = Iterator.continually(next()).takeWhile(_.isDefined).flatten.toVector
    def until(p: String => Boolean): Option[String] =
      Iterator.continually(next()).takeWhile(_.isDefined).flatten.find(p)
  }

  private def held(socket: Socket): Held = {
    val in = socket.getInputStream
    val s = status(in)
    if (s != 200) throw new java.lang.AssertionError(s"status $s")
    new Held(in)
  }

  private def holders(a: Admissions^): Vector[String] =
    got(a.standing).held.flatMap(_.holder).map(_.command)

  /** `p` of `a`'s holders, waited for up to 2 s. */
  private def eventually(a: Admissions^)(p: Vector[String] => Boolean): Boolean = {
    val until = System.nanoTime() + 2.seconds.toNanos
    var met = p(holders(a))
    while (!met && System.nanoTime() < until) {
      Thread.sleep(10)
      met = p(holders(a))
    }
    met
  }

  private def statusOf(l: Listener^, raw: String): Int = {
    val s = connected(l)
    try {
      s.getOutputStream.write(raw.getBytes(ISO_8859_1))
      status(s.getInputStream)
    } finally s.close()
  }

  val tests = Tests {
    test("admit holds while its connection is open, and is freed when the client closes") {
      val a = new InMemoryAdmissions(allocatable)
      val l = listening(a)
      try {
        val s = connected(l)
        admit(s, Vector("./mill", "compile"))
        // A `waiting` line may come first: one beat can pass before the admitted body begins.
        val first = held(s).until(!_.startsWith("waiting "))
        val holding = holders(a)
        s.close()
        (first, holding, eventually(a)(_.isEmpty)) ==>
          (Some("admitted 2"), Vector("./mill compile"), true)
      } finally l.close()
    }

    test("a second sees waiting lines, and is admitted when the first closes") {
      val a = new InMemoryAdmissions(allocatable)
      val l = listening(a)
      try {
        val one = connected(l)
        admit(one, Vector("./mill", "first"))
        val _ = held(one).until(_.startsWith("admitted "))
        val two = connected(l)
        try {
          admit(two, Vector("./mill", "second"))
          val lines = held(two)
          val waiting = lines.until(_ => true)
          one.close()
          val admitted = lines.until(!_.startsWith("waiting "))
          (waiting.exists(_.startsWith("waiting Queued ")), admitted) ==> (true, Some("admitted 2"))
        } finally two.close()
      } finally l.close()
    }

    test("no line begins it: unrequested") {
      val a = new InMemoryAdmissions(allocatable)
      val l = listening(a)
      try {
        val s = connected(l)
        try {
          admit(s, Vector("ls", "-l"))
          held(s).all() ==> Vector("unrequested")
        } finally s.close()
      } finally l.close()
    }

    test("an unreadable requests file: unavailable, naming it") {
      val a = new InMemoryAdmissions(allocatable)
      val l = listening(a)
      try {
        val s = connected(l)
        try {
          admit(s, Vector("./mill"), dir = Broken)
          held(s).all() ==> Vector(s"unavailable `$Broken/.grit/requests`, line 1: no amount")
        } finally s.close()
      } finally l.close()
    }

    test("over the machine: admitted cut to it, its cores the cut's") {
      val a = new InMemoryAdmissions(allocatable)
      val l = listening(a)
      try {
        val s = connected(l)
        try {
          admit(s, Vector("hog"))
          held(s).until(!_.startsWith("waiting ")) ==> Some("admitted 4")
        } finally s.close()
      } finally l.close()
    }

    test("not admitted in time: refused, naming why") {
      val why = NotAdmitted.ResourceLimit(
        ResourceRequest(build, got(Amount.of("2Gi", "2"))),
        Admissions.Within,
        CapacityStanding(allocatable, Vector.empty, Vector.empty).totals
      )
      val a = new Admissions {
        def admit(
            r: ResourceRequest,
            h: CapacityHolder,
            w: FiniteDuration
        ): Either[NotAdmitted, Admission^] = Left(why)
        def standing: Either[String, CapacityStanding] = Left("not asked")
      }
      val l = listening(a)
      try {
        val s = connected(l)
        try {
          admit(s, Vector("./mill"))
          held(s).all() ==> Vector(s"refused ${why.message}")
        } finally s.close()
      } finally l.close()
    }

    test("an unknown v is 400") {
      val a = new InMemoryAdmissions(allocatable)
      val l = listening(a)
      try {
        val s = connected(l)
        try {
          admit(s, Vector("./mill"), v = 2)
          (status(s.getInputStream), holders(a)) ==> (400, Vector.empty)
        } finally s.close()
      } finally l.close()
    }

    test("no token, or a wrong one, is 401") {
      val a = new InMemoryAdmissions(allocatable)
      val l = listening(a)
      try {
        def capacity(auth: String): Int = statusOf(
          l,
          s"GET /command/machine_capacity HTTP/1.1\r\nHost: 127.0.0.1\r\n${auth}Connection: close\r\n\r\n"
        )
        (
          capacity(""),
          capacity("Authorization: Bearer wrong\r\n"),
          capacity(s"Authorization: Bearer $Token\r\n")
        ) ==> (401, 401, 200)
      } finally l.close()
    }

    test("capacity is the standing written, each holder by its command and none as another run") {
      // Ahead of the listener's clock, so every age is 0s however long the request takes.
      val now = Instant.now().plusSeconds(60)
      val ours = CapacityHolder.of(
        "./mill compile",
        MachineName.place(MachineName.Local, got(Directory.of(Checkout)))
      )
      val request = ResourceRequest(build, got(Amount.of("1Gi", "1")))
      val stood = CapacityStanding(
        allocatable,
        Vector(
          CapacityStanding.Hold(Some(ours), request, now),
          CapacityStanding.Hold(None, request, now)
        ),
        Vector.empty
      )
      val a = new Admissions {
        def admit(
            r: ResourceRequest,
            h: CapacityHolder,
            w: FiniteDuration
        ): Either[NotAdmitted, Admission^] =
          Left(NotAdmitted.Unavailable("not asked"))
        def standing: Either[String, CapacityStanding] = Right(stood)
      }
      val l = listening(a)
      try {
        val s = connected(l)
        try {
          s.getOutputStream.write(
            ("GET /command/machine_capacity HTTP/1.1\r\nHost: 127.0.0.1\r\n" +
              s"Authorization: Bearer $Token\r\nConnection: close\r\n\r\n").getBytes(ISO_8859_1)
          )
          val in = s.getInputStream
          val code = status(in)
          val body = new String(in.readAllBytes(), UTF_8)
          (code, body) ==> (
            200,
            """Total 4Gi 4: 2Gi 2 held, 2Gi 2 free.
              |`build`, capped at 2Gi 2: 2Gi 2 held, 0Gi 0 free.
              |Held:
              |- `build` 1Gi 1 for 0s, by `./mill compile`
              |- `build` 1Gi 1 for 0s, by another run""".stripMargin
          )
        } finally s.close()
      } finally l.close()
    }

    test("a holder's command is redacted and cut") {
      val a = new InMemoryAdmissions(allocatable)
      val l = listening(a)
      try {
        val s = connected(l)
        try {
          admit(s, Vector("./mill", "sekret", "x" * 300))
          val _ = held(s).until(_.startsWith("admitted "))
          holders(a) ==> Vector("./mill [redacted] " + "x" * 182)
        } finally s.close()
      } finally l.close()
    }
  }
}
