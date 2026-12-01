package grit.models

import java.time.{DayOfWeek, Instant, LocalDate, LocalTime}

import grit.core.clock.SetClock
import grit.core.message.{Message, Tokens, Usage}
import grit.core.model.{
  Assignment,
  Catalog,
  CatalogJson,
  CatalogVersion,
  Grade,
  Known,
  Ladder,
  ModelId,
  ModelRef,
  NameRepair,
  Pinned,
  PriceRise,
  Pricing,
  Profile,
  Rates,
  Settings,
  Source,
  Upstream
}
import grit.core.provider.{ModelRequest, Models, Provider, ProviderError}
import grit.core.secret.Variable
import grit.core.store.{Db, InMemoryModelSettingStore, StoreError, Tx}
import grit.core.visibility.Subject
import grit.dbos.sql.TestTx

import utest.*

object CatalogModelsTests extends TestSuite {

  private object FakeDb extends Db {
    def read[A](subject: Subject)(body: (Tx^) ?=> Either[StoreError, A]): Either[StoreError, A] =
      body(using TestTx.fake)
  }

  private val seed: Catalog = Seed.catalog.getOrElse(sys.error("the seed"))
  private val turnPair = seed.policy.turn.first.assignment.ref

  /** These rates, as `Rates.of` admits them. */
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
  private val offR: Rates = rates("0.15", "0.15", "0.003", "0.6")

  /** DeepSeek flash's advertised rates, by the hour: its peak 01:00-04:00 and 06:00-10:00 UTC on
    * weekdays, and half of every rate at any other hour.
    */
  private val flashPricing: Pricing = Pricing
    .of(rates("0.3", "0.3", "0.006", "1.2"), Vector.empty, Some(Pricing.OffPeak(peaks, offR)))
    .fold(why => throw new java.lang.AssertionError(why), identity)

  /** Keys with each of `variables` set. */
  private def keys(variables: Variable*): Keys =
    Keys
      .of(variables.map(Variable.value(_) -> "k").toMap)
      .toOption
      .flatten
      .getOrElse(sys.error("no keys"))

  private def pinned(model: String, upstream: String): Pinned = (for {
    id <- ModelId.of(model)
    at <- Upstream.of(upstream)
  } yield Pinned(
    CatalogVersion("v"),
    Grade.Standard,
    Assignment(ModelRef(id, Some(at)), 64, None),
    Settings.of(None)
  )).getOrElse(sys.error(s"$model @ $upstream"))

  /** [[Models]] that calls no model: every pin's provider answers one reply, [[StubProvider]]'s,
    * carrying `usage`'s figures.
    */
  private final class RatedModels(usage: Usage) extends Models {

    private val reply: Message.Assistant = Message.said("hi", StubProvider.Model, usage)

    private val one: Provider = new Provider {
      def complete(request: ModelRequest): Either[ProviderError, Message.Assistant] = Right(reply)
    }

    def catalog(): Either[String, Catalog] = Right(seed)

    def provider(pinned: Pinned): Provider^ = one
  }

  val tests = Tests {
    test(
      "the seed's dream role is its own rung, claude-haiku-5.5 at 8192 tokens, and part of its version"
    ) {
      val haiku = ModelId.of("anthropic/claude-haiku-5.5").map(ModelRef(_, None))
      (
        haiku.map(Assignment(_, 8192, None)),
        seed.dream.first.assignment == seed.pin.summary.first.assignment,
        seed.withPolicy(seed.policy.copy(dream = seed.policy.summary)).version == seed.version
      ) ==> (Some(seed.dream.first.assignment), false, false)
    }

    test(
      "the catalog in force is the seed with every kept model setting laid over it, in the order kept"
    ) {
      val settings = new InMemoryModelSettingStore
      val models = new CatalogModels(
        keys(OpenRouterConfig.KeyVar),
        seed,
        FakeDb,
        settings
      )
      models.catalog() ==> Right(seed)
      val on = LocalDate.of(2026, 9, 25)
      val asSent =
        Profile(turnPair, names = Known.Of(NameRepair.AsSent, Source.Measured("probe", on, 4, 4)))
      settings.keep(asSent, "nick", Instant.EPOCH)(using TestTx.fake)
      val now = models.catalog()
      now.map(_.version) ==> Right(seed.overlaid(Vector(asSent)).version)
      assert(now.map(_.version) != Right(seed.version))
      now.map(c => Settings.of(c.profile(turnPair)).names) ==> Right(NameRepair.AsSent)
    }

    test(
      "the seed costs GLM 5.3 flash at Z.ai at 3.08 characters a token, fitted from the coder bench's ledger rows, and leaves Claude 5.5 at Anthropic's API at the estimator's own"
    ) {
      // Every call of the bench's 16 recorded runs cost 1.005 or more of its input at 3.08.
      val glm = seed.profile(pinned("z-ai/glm-5.3-flash", "z-ai/fp8").assignment.ref)
      val claude = Vector("haiku", "sonnet", "opus").map(m =>
        seed.profile(pinned(s"anthropic/claude-$m-5-5", "api.anthropic.com").assignment.ref)
      )
      (
        glm.map(p => Settings.of(Some(p)).density.map(_.perToken)),
        claude.map(_.map(p => Settings.of(Some(p)).density))
      ) ==> (Some(Some(3.08)), Vector.fill(3)(Some(None)))
    }

    test(
      "the seed knows the 1,000,000-token context of Claude Haiku, Sonnet and Opus 5.5 at Anthropic's API, by the ids that API names them"
    ) {
      Vector("haiku", "sonnet", "opus").map(m =>
        seed
          .profile(pinned(s"anthropic/claude-$m-5-5", "api.anthropic.com").assignment.ref)
          .map(_.contextLength)
      ) ==> Vector.fill(3)(
        Some(
          Known.Of(
            grit.core.message.Tokens(1_000_000),
            Source.Advertised(LocalDate.of(2026, 11, 10))
          )
        )
      )
    }

    test(
      "the seed prices Claude Haiku, Sonnet and Opus 5.5 at Anthropic's API from its pricing page, and Nick declares each, routed or not, best within 500,000 tokens"
    ) {
      def rates(input: String, write: String, read: String, output: String) =
        Rates
          .of(BigDecimal(input), BigDecimal(write), BigDecimal(read), BigDecimal(output))
          .fold(why => throw new java.lang.AssertionError(why), identity)
      val page = Source.Advertised(LocalDate.of(2026, 10, 29))
      val haiku = Pricing
        .of(
          rates("0.10", "0.125", "0.01", "0.50"),
          Vector(Pricing.Tier(Tokens(100_000), rates("0.50", "0.625", "0.05", "2.50")))
        )
        .fold(why => throw new java.lang.AssertionError(why), identity)
      val direct = Vector("haiku", "sonnet", "opus").map(m =>
        seed.profile(pinned(s"anthropic/claude-$m-5-5", "api.anthropic.com").assignment.ref)
      )
      val routed = ModelId
        .of("anthropic/claude-haiku-5.5")
        .flatMap(id => seed.profile(ModelRef(id, None)))
      val best = Known.Of(Tokens(500_000), Source.Declared("nick", LocalDate.of(2026, 11, 10)))
      (
        direct.map(_.map(_.pricing)),
        (direct :+ routed).map(_.map(_.effectiveContext)),
        routed.map(_.pricing)
      ) ==> (
        Vector(
          Some(Known.Of(haiku, page)),
          Some(Known.Of(Pricing.flat(rates("2", "2.50", "0.10", "10")), page)),
          Some(Known.Of(Pricing.flat(rates("4", "5", "0.20", "20")), page))
        ),
        Vector.fill(4)(Some(best)),
        Some(Known.Unmeasured)
      )
    }

    test(
      "the seed bills Claude Haiku 5.5's turns at Anthropic's API past its first price rise, by Nick's declaration; its other Claude pairs keep the rise's bound"
    ) {
      val direct = Vector("haiku", "sonnet", "opus").map(m =>
        seed.profile(pinned(s"anthropic/claude-$m-5-5", "api.anthropic.com").assignment.ref)
      )
      val routed = ModelId
        .of("anthropic/claude-haiku-5.5")
        .flatMap(id => seed.profile(ModelRef(id, None)))
      (direct :+ routed).map(_.map(_.priceRise)) ==> Vector(
        Some(Known.Of(PriceRise.Billed, Source.Declared("nick", LocalDate.of(2026, 11, 27)))),
        Some(Known.Unmeasured),
        Some(Known.Unmeasured),
        Some(Known.Unmeasured)
      )
    }

    test(
      "a pin served by a Messages API goes to its Messages provider, any other to OpenRouter; one without its key refuses every call naming the variable"
    ) {
      val direct = pinned("anthropic/claude-haiku-5-5", "api.anthropic.com")
      val deepSeek = pinned("deepseek/deepseek-flash", "api.deepseek.com")
      val routed = pinned("anthropic/claude-haiku-5.5", "anthropic")
      val hi = ModelRequest("s", Vector(Message.User("hi")))
      // Which provider serves `p`; a refusing one says why, with no call made.
      def served(keys: Keys, p: Pinned): String =
        new CatalogModels(keys, seed, FakeDb, new InMemoryModelSettingStore)
          .provider(p) match {
          case _: AnthropicProvider => "Anthropic"
          case _: OpenRouterProvider => "OpenRouter"
          case other => other.complete(hi).fold(_.toString, _ => "answered")
        }
      val both = keys(OpenRouterConfig.KeyVar, MessagesApi.Anthropic.keyVar)
      (
        served(both, direct),
        served(both, routed),
        served(keys(MessagesApi.Anthropic.keyVar), routed),
        served(keys(OpenRouterConfig.KeyVar), direct),
        served(keys(MessagesApi.DeepSeek.keyVar), deepSeek),
        served(both, deepSeek)
      ) ==> (
        "Anthropic",
        "OpenRouter",
        "Refused(OPENROUTER_API_KEY is not set, but the model catalog calls anthropic/claude-haiku-5.5 @ anthropic, which needs it)",
        "Refused(ANTHROPIC_API_KEY is not set, but the model catalog calls anthropic/claude-haiku-5-5 @ api.anthropic.com, which needs it)",
        "Anthropic",
        "Refused(DEEPSEEK_API_KEY is not set, but the model catalog calls deepseek/deepseek-flash @ api.deepseek.com, which needs it)"
      )
    }

    test(
      "the seed prices DeepSeek flash at DeepSeek's API by the hour, peak 01:00-04:00 and 06:00-10:00 UTC on weekdays and half at other hours; every seed profile's stored form reads back"
    ) {
      val byHour = Known.Of(flashPricing, Source.Advertised(LocalDate.of(2026, 11, 30)))
      (
        seed
          .profile(pinned("deepseek/deepseek-flash", "api.deepseek.com").assignment.ref)
          .map(_.pricing),
        seed.profiles.map(p => CatalogJson.readProfile(CatalogJson.writeProfile(p)))
      ) ==> (Some(byHour), seed.profiles.map(Right(_)))
    }

    test(
      "over models, the seed's DeepSeek flash pin is priced by the instant its call started: half its peak rates outside them, its peak rates in them"
    ) {
      val id = ModelId.of("deepseek/deepseek-flash").getOrElse(sys.error("no id"))
      val pin = seed
        .pinned(Ladder.one(Assignment(ModelRef(id, Some(Upstream.DeepSeekApi)), 8192, None)))
        .first
      val asked = ModelRequest("s", Vector(Message.User("hi")))
      // 2,000,000 in, 1,000,000 of them cache reads, and 1,000,000 out: $1.506 at peak, $0.753
      // off it. The provider's own cost is none of the pricing's, so a wrap never made shows.
      val rated = new RatedModels(
        Usage(Tokens(2_000_000), Tokens(1_000_000), Tokens(1_000_000), Some(BigDecimal(999)))
      )
      def cost(started: String): Either[ProviderError, Option[BigDecimal]] =
        PricedByStart
          .over(rated, new SetClock(Instant.parse(started)))
          .provider(pin)
          .complete(asked)
          .map(_.usage.costUsd)
      // 02:30 UTC on a Tuesday is in DeepSeek's peak hours; 05:00 is outside them.
      (
        cost("2026-12-01T05:00:00Z"),
        cost("2026-12-01T02:30:00Z"),
        PricedByStart.over(rated, new SetClock(Instant.EPOCH)).provider(pin) ne rated.provider(pin)
      ) ==> (Right(Some(BigDecimal("0.753"))), Right(Some(BigDecimal("1.506"))), true)
    }

    test("the stub answers the turn's pin with its delayed provider, every other role's with one") {
      val stub = new StubModels(delayMs = 200)
      val pins = StubModels.Catalog.pin
      val turn = stub.provider(pins.turn.first)
      val summary = stub.provider(pins.summary.first)
      val query = stub.provider(pins.query.first)
      val heard = stub.provider(StubModels.Catalog.heard.first)
      assert(summary ne turn, query eq summary, heard eq summary)
      val hi = grit.core.provider.ModelRequest("s", Vector(grit.core.message.Message.User("hi")))
      def waited(p: grit.core.provider.Provider^): Boolean = {
        val start = System.nanoTime()
        val _ = p.complete(hi)
        System.nanoTime() - start >= 200_000_000L
      }
      // The delay is a floor on the turn's call; the others answer at once, far under it.
      (waited(turn), waited(summary)) ==> (true, false)
    }
  }
}
