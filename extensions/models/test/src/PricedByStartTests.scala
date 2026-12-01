package grit.models

import java.time.{DayOfWeek, Instant, LocalTime}

import grit.core.clock.SetClock
import grit.core.message.{Message, Tokens, Usage}
import grit.core.model.{Pricing, Rates}
import grit.core.provider.{Delta, ModelRequest, Provider, ProviderError}

import utest.*

/** The expected figures are worked by hand, as `PricingTests`' are: DeepSeek flash's rates. */
object PricedByStartTests extends TestSuite {

  private def rates(input: String, write: String, read: String, output: String): Rates =
    Rates
      .of(BigDecimal(input), BigDecimal(write), BigDecimal(read), BigDecimal(output))
      .fold(why => throw new java.lang.AssertionError(why), identity)

  private val weekdays: Set[DayOfWeek] =
    Set(
      DayOfWeek.MONDAY,
      DayOfWeek.TUESDAY,
      DayOfWeek.WEDNESDAY,
      DayOfWeek.THURSDAY,
      DayOfWeek.FRIDAY
    )
  private val peaks: Vector[Pricing.Peak] = Vector(
    Pricing.Peak(weekdays, LocalTime.of(1, 0), LocalTime.of(4, 0)),
    Pricing.Peak(weekdays, LocalTime.of(6, 0), LocalTime.of(10, 0))
  )
  private val flash: Pricing = Pricing
    .of(
      rates("0.3", "0.3", "0.006", "1.2"),
      Vector.empty,
      Some(Pricing.OffPeak(peaks, rates("0.15", "0.15", "0.003", "0.6")))
    )
    .fold(why => throw new java.lang.AssertionError(why), identity)

  private def t(s: String): Instant = Instant.parse(s)

  private val asked: ModelRequest = ModelRequest("s", Vector(Message.User("hi")))

  /** A provider that answers as the stub does, its usage [[Straddling.Million]], and moves
    * `clock` to `to` first: a call that ends in another hour than it started. `stream` moves the
    * clock the same way, tells `onDelta` one delta and returns that same reply.
    */
  private final class Straddling(clock: SetClock, to: Instant) extends Provider {

    def complete(request: ModelRequest): Either[ProviderError, Message.Assistant] = {
      clock.at = to
      Straddling.reply(request)
    }

    override def stream(
        request: ModelRequest,
        onDelta: Delta => Unit
    ): Either[ProviderError, Message.Assistant] = {
      val answer = complete(request)
      onDelta(Delta.Text(Straddling.Said))
      answer
    }
  }

  private object Straddling {

    /** The one delta `stream` tells, before it returns its reply. */
    val Said = "a delta of the reply"

    def reply(request: ModelRequest): Either[ProviderError, Message.Assistant] =
      new StubProvider().complete(request).map(_.copy(usage = Million))

    /** 2,000,000 input, 1,000,000 of them read from the cache and 1,000,000 uncached, and
      * 1,000,000 output; a cost of the provider's own, which the pricing replaces.
      */
    val Million: Usage =
      Usage(Tokens(2_000_000), Tokens(1_000_000), Tokens(1_000_000), Some(BigDecimal(999)))
  }

  val tests = Tests {
    test("a reply is priced by the instant its call started, though it ends in another hour") {
      def priced(from: String, to: String) = {
        val clock = new SetClock(t(from))
        new PricedByStart(new Straddling(clock, t(to)), flash, clock)
      }
      val morning = priced("2026-12-01T03:59:59Z", "2026-12-01T04:00:01Z")
      val streamed = priced("2026-12-01T03:59:59Z", "2026-12-01T04:00:01Z")
      val offPeak = priced("2026-12-01T05:00:00Z", "2026-12-01T06:00:01Z")
      val told = Vector.newBuilder[Delta]
      val streaming = streamed.stream(asked, d => told += d).map(_.usage.costUsd)
      (
        morning.complete(asked).map(_.usage.costUsd),
        streaming,
        offPeak.complete(asked).map(_.usage.costUsd),
        told.result()
      ) ==> (
        Right(Some(BigDecimal("1.506"))),
        Right(Some(BigDecimal("1.506"))),
        Right(Some(BigDecimal("0.753"))),
        Vector(Delta.Text(Straddling.Said))
      )
    }

    test("over models, a pin whose pricing has no hours gets its models' own provider, itself") {
      val stub = new StubModels()
      val pin = StubModels.Catalog.pin.turn.first
      val over = PricedByStart.over(stub, new SetClock(Instant.EPOCH))
      assert(over.provider(pin) eq stub.provider(pin))
      over.catalog() ==> stub.catalog()
    }
  }
}
