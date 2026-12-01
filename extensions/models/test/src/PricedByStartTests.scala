package grit.models

import java.time.DayOfWeek.{FRIDAY, MONDAY, THURSDAY, TUESDAY, WEDNESDAY}
import java.time.{DayOfWeek, Instant, LocalTime}

import grit.core.clock.SetClock
import grit.core.message.{Message, Tokens, Usage}
import grit.core.model.{Pricing, Rates}
import grit.core.provider.{ModelRequest, Provider, ProviderError}

import utest.*

/** The expected figures are worked by hand, USD per million tokens, not from the code. */
object PricedByStartTests extends TestSuite {

  private def rates(input: String, write: String, read: String, output: String): Rates =
    Rates
      .of(BigDecimal(input), BigDecimal(write), BigDecimal(read), BigDecimal(output))
      .fold(why => throw new java.lang.AssertionError(why), identity)

  private val weekdays: Set[DayOfWeek] = Set(MONDAY, TUESDAY, WEDNESDAY, THURSDAY, FRIDAY)

  private val flash = Pricing
    .of(
      rates("0.3", "0.3", "0.006", "1.2"),
      Vector.empty,
      Some(
        Pricing.OffPeak(
          Vector(
            Pricing.Peak(weekdays, LocalTime.of(1, 0), LocalTime.of(4, 0)),
            Pricing.Peak(weekdays, LocalTime.of(6, 0), LocalTime.of(10, 0))
          ),
          rates("0.15", "0.15", "0.003", "0.6")
        )
      )
    )
    .fold(why => throw new java.lang.AssertionError(why), identity)

  private def t(s: String): Instant = Instant.parse(s)

  private val asked = ModelRequest("s", Vector(Message.User("hi")))

  /** A provider whose call ends at `to`: it moves `clock` there, and replies with 1,000,000
    * uncached, 1,000,000 read and 1,000,000 out (1.506 at peak, 0.753 off-peak), costed 999.
    */
  private final class Straddling(clock: SetClock, to: Instant) extends Provider {
    def complete(request: ModelRequest): Either[ProviderError, Message.Assistant] = {
      clock.at = to
      new StubProvider()
        .complete(asked)
        .map(
          _.copy(usage =
            Usage(Tokens(2_000_000), Tokens(1_000_000), Tokens(1_000_000), Some(BigDecimal(999)))
          )
        )
    }
  }

  val tests = Tests {
    test("a reply is priced by the instant its call started, though it ends in another hour") {
      val completing = new SetClock(t("2026-12-01T03:59:59Z"))
      val streaming = new SetClock(t("2026-12-01T03:59:59Z"))
      val offPeak = new SetClock(t("2026-12-01T05:00:00Z"))
      (
        new PricedByStart(new Straddling(completing, t("2026-12-01T04:00:01Z")), flash, completing)
          .complete(asked)
          .map(_.usage.costUsd),
        new PricedByStart(new Straddling(streaming, t("2026-12-01T04:00:01Z")), flash, streaming)
          .stream(asked, _ => ())
          .map(_.usage.costUsd),
        new PricedByStart(new Straddling(offPeak, t("2026-12-01T06:00:01Z")), flash, offPeak)
          .complete(asked)
          .map(_.usage.costUsd)
      ) ==> (
        Right(Some(BigDecimal("1.506"))),
        Right(Some(BigDecimal("1.506"))),
        Right(Some(BigDecimal("0.753")))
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
