package grit.core.model

import java.time.{DayOfWeek, LocalDate, LocalTime}
import java.util.Locale

import grit.core.message.Tokens
import grit.std.either.Traversal.sequence

/** The stored JSON forms of a [[Catalog]] (the seed file's form) and of a [[TurnProfile]].
  * Written by hand: it is persisted data, so a rename in Scala must not change it, and reading
  * it is total. An unmeasured setting is an absent key.
  */
object CatalogJson {

  /** The catalog's form, as the seed file holds it. */
  def write(c: Catalog): ujson.Value = content(c.policy, c.profiles)

  /** The catalog `v` encodes, or the first thing wrong with it, named by its path. Its policy's
    * `dream`, when absent, is `summary`'s ladder.
    */
  def read(v: ujson.Value): Either[String, Catalog] =
    for {
      o <- obj(v, "catalog")
      policy <- field(o, "policy", "catalog").flatMap(readPolicy)
      list <- field(o, "profiles", "catalog").flatMap(_.arrOpt.toRight("profiles is not a list"))
      profiles <- sequence(
        list.toVector.zipWithIndex.map((p, i) => readProfile(p, s"profiles[$i]"))
      )
    } yield Catalog.of(policy, profiles)

  /** One profile's form, as the seed lists it: its pair, then each known setting. */
  def writeProfile(p: Profile): ujson.Value = profile(p)

  /** The profile `v` encodes, or the first thing wrong with it, named by its path. */
  def readProfile(v: ujson.Value): Either[String, Profile] = readProfile(v, "profile")

  /** The settings a [[Setting]] is named by, in the stored form's words. */
  val SettingNames: Vector[String] =
    Vector("strict", "replay", "names", "repairs", "afterResult", "guidance")

  /** `s`'s name and value in the stored form's words; a set of repairs is its words
    * separated by `, `, in order.
    */
  def spelled(s: Setting): (String, String) = s match {
    case Setting.Strict(v) => ("strict", StrictWords.of(v))
    case Setting.Replay(v) => ("replay", ReplayWords.of(v))
    case Setting.Names(v) => ("names", NameWords.of(v))
    case Setting.Repairs(v) => ("repairs", v.toVector.map(RepairWords.of).sorted.mkString(", "))
    case Setting.AfterResult(v) => ("afterResult", AfterWords.of(v))
    case Setting.Guidance(v) => ("guidance", GuidanceWords.of(v))
  }

  /** The words setting `name` takes, in the stored form; empty for a name that is no setting.
    * `repairs` takes a comma-separated list of its words.
    */
  def settingWords(name: String): Vector[String] = name match {
    case "strict" => StrictSchemas.values.toVector.map(StrictWords.of)
    case "replay" => ReasoningReplay.values.toVector.map(ReplayWords.of)
    case "names" => NameRepair.values.toVector.map(NameWords.of)
    case "repairs" => ArgRepair.values.toVector.map(RepairWords.of)
    case "afterResult" => AfterToolResult.values.toVector.map(AfterWords.of)
    case "guidance" => ToolGuidance.values.toVector.map(GuidanceWords.of)
    case _ => Vector.empty
  }

  /** The setting `name` (one of [[SettingNames]]) at `value`, in the stored form's words; for
    * `repairs`, a comma-separated list, empty for none. `Left` names what was wrong and the
    * words it takes.
    */
  def setting(name: String, value: String): Either[String, Setting] = {
    val v = ujson.Str(value.trim)
    name match {
      case "strict" => StrictWords.read(v, name).map(Setting.Strict(_))
      case "replay" => ReplayWords.read(v, name).map(Setting.Replay(_))
      case "names" => NameWords.read(v, name).map(Setting.Names(_))
      case "afterResult" => AfterWords.read(v, name).map(Setting.AfterResult(_))
      case "guidance" => GuidanceWords.read(v, name).map(Setting.Guidance(_))
      case "repairs" =>
        val words = value.split(",").toVector.map(_.trim).filter(_.nonEmpty)
        sequence(words.zipWithIndex.map((w, i) => RepairWords.read(ujson.Str(w), s"$name[$i]")))
          .map(rs => Setting.Repairs(rs.toSet))
      case other => Left(s"$other is not a setting: one of ${SettingNames.mkString(", ")}")
    }
  }

  /** A pin, as a turn profile writes each of its pins. */
  def writePinned(p: Pinned): ujson.Value = pinned(p)

  /** The turn profile's form: its three roles' pins. */
  def writeTurn(t: TurnProfile): ujson.Value = profilePins(t.turn, t.summary, t.query)

  /** The turn profile `v` encodes, or the first thing wrong with it, named by its path. */
  def readTurn(v: ujson.Value): Either[String, TurnProfile] =
    for {
      o <- obj(v, "turn profile")
      turn <- field(o, "turn", "turn profile").flatMap(readPins(_, "turn"))
      summary <- field(o, "summary", "turn profile").flatMap(readPins(_, "summary"))
      query <- field(o, "query", "turn profile").flatMap(readPins(_, "query"))
    } yield TurnProfile.of(turn, summary, query)

  /** `dream` is written only when it is not the summary's ladder, so a catalog stored before
    * the role existed keeps its form and its version.
    */
  private[model] def content(policy: Policy, profiles: Vector[Profile]): ujson.Value = {
    val roles = Vector(
      "turn" -> ladder(policy.turn),
      "summary" -> ladder(policy.summary),
      "query" -> ladder(policy.query),
      "heard" -> ladder(policy.heard)
    ) ++ Option.when(policy.dream != policy.summary)("dream" -> ladder(policy.dream))
    ujson.Obj(
      "policy" -> ujson.Obj.from(roles),
      "profiles" -> ujson.Arr.from(profiles.map(profile))
    )
  }

  private[model] def profilePins(turn: Pins, summary: Pins, query: Pins): ujson.Value =
    ujson.Obj("turn" -> pins(turn), "summary" -> pins(summary), "query" -> pins(query))

  /** An enum's stored words: `word` spells each case (an exhaustive match, so a new case
    * does not compile until it has a word); reading finds the case in `cases` so spelled.
    */
  private final class Words[E](cases: Vector[E], word: E => String) {
    def of(e: E): String = word(e)
    def read(v: ujson.Value, at: String): Either[String, E] =
      v.strOpt
        .flatMap(w => cases.find(word(_) == w))
        .toRight(s"$at is not one of ${cases.map(word).mkString(", ")}")
  }

  private val StrictWords: Words[StrictSchemas] = Words(
    StrictSchemas.values.toVector,
    {
      case StrictSchemas.Enforced => "enforced"
      case StrictSchemas.WhenRequired => "when-required"
      case StrictSchemas.Ignored => "ignored"
      case StrictSchemas.Rejected => "rejected"
    }
  )
  private val ReplayWords: Words[ReasoningReplay] = Words(
    ReasoningReplay.values.toVector,
    {
      case ReasoningReplay.Details => "details"
      case ReasoningReplay.Dropped => "dropped"
      case ReasoningReplay.Latest => "latest"
    }
  )
  private val NameWords: Words[NameRepair] = Words(
    NameRepair.values.toVector,
    {
      case NameRepair.AsSent => "as-sent"
      case NameRepair.HarmonyCut => "harmony-cut"
    }
  )
  private val RepairWords: Words[ArgRepair] = Words(
    ArgRepair.values.toVector,
    {
      case ArgRepair.QuotedNumber => "quoted-number"
      case ArgRepair.QuotedList => "quoted-list"
      case ArgRepair.CarriedParameter => "carried-parameter"
    }
  )

  private val QuirkWords: Words[WireQuirk] = Words(
    WireQuirk.values.toVector,
    {
      case WireQuirk.ClearThinking => "clear-thinking"
      case WireQuirk.EmptyReasoningContent => "empty-reasoning-content"
    }
  )

  /** `repair` as it is written in stored forms: `quoted-number`, `quoted-list`,
    * `carried-parameter`.
    */
  def argRepair(repair: ArgRepair): String = RepairWords.of(repair)

  /** The repair written `v` ([[argRepair]]'s form), or why it is none. */
  def readArgRepair(v: ujson.Value): Either[String, ArgRepair] = RepairWords.read(v, "a repair")

  /** How the catalog writes `effort`: `minimal`, `low`, `medium`, `high`, `xhigh`, `max`. */
  def effort(effort: Effort): String = EffortWords.of(effort)

  /** The effort written `v` ([[effort]]'s form), or why it is none. */
  def readEffort(v: ujson.Value): Either[String, Effort] = EffortWords.read(v, "an effort")

  /** How the catalog writes `replay`: `details`, `dropped`, `latest`. */
  def replay(replay: ReasoningReplay): String = ReplayWords.of(replay)

  /** The replay written `v` ([[replay]]'s form), or why it is none. */
  def readReplay(v: ujson.Value): Either[String, ReasoningReplay] = ReplayWords.read(v, "a replay")

  private val AfterWords: Words[AfterToolResult] = Words(
    AfterToolResult.values.toVector,
    {
      case AfterToolResult.UserMessage => "user-message"
      case AfterToolResult.InLastResult => "in-last-result"
    }
  )
  private val GuidanceWords: Words[ToolGuidance] = Words(
    ToolGuidance.values.toVector,
    {
      case ToolGuidance.SchemaOnly => "schema-only"
      case ToolGuidance.SystemLines => "system-lines"
    }
  )
  private val RiseWords: Words[PriceRise] = Words(
    PriceRise.values.toVector,
    {
      case PriceRise.EndsTurn => "ends-turn"
      case PriceRise.Billed => "billed"
    }
  )
  private val GradeWords: Words[Grade] = Words(Grade.values.toVector, _.word)
  private val EffortWords: Words[Effort] = Words(Effort.values.toVector, _.word)

  // Writing. A rung or pin at [[Grade.Standard]] has no grade key, and a role of one rung is
  // written as that rung, not a list: the forms stored before ladders, unchanged.

  /** `r` as a catalog writes a pair: `{"model"}`, with `"upstream"` when it names one. */
  def writeRef(r: ModelRef): ujson.Obj = ref(r, ujson.Obj())

  /** What [[writeRef]] wrote, as the pair; why not, naming `at`, when it does not read. */
  def readRef(v: ujson.Value, at: String): Either[String, ModelRef] =
    v.objOpt.toRight(s"$at is not an object").flatMap(readRef(_, at))

  private def ref(r: ModelRef, into: ujson.Obj): ujson.Obj = {
    into("model") = ModelId.value(r.model)
    r.upstream.foreach(u => into("upstream") = Upstream.value(u))
    into
  }

  private def assignment(a: Assignment, into: ujson.Obj = ujson.Obj()): ujson.Obj = {
    val o = ref(a.ref, into)
    o("maxTokens") = a.maxTokens
    a.effort.foreach(e => o("effort") = EffortWords.of(e))
    // Written only when set, so every assignment kept before it keeps its bytes and version.
    a.replay.foreach(r => o("replay") = ReplayWords.of(r))
    o
  }

  private def graded(g: Grade, into: ujson.Obj): ujson.Obj = {
    if (g != Grade.Standard) into("grade") = GradeWords.of(g)
    into
  }

  private def rung(r: Rung): ujson.Value = assignment(r.assignment, graded(r.grade, ujson.Obj()))

  private def ladder(l: Ladder): ujson.Value =
    if (l.rest.isEmpty) rung(l.first) else ujson.Arr.from(l.rungs.map(rung))

  private def pins(p: Pins): ujson.Value =
    if (p.rest.isEmpty) pinned(p.first) else ujson.Arr.from(p.all.map(pinned))

  private def repairs(set: Set[ArgRepair]): ujson.Value =
    ujson.Arr.from(set.toVector.map(RepairWords.of).sorted.map(ujson.Str(_)))

  private def quirks(set: Set[WireQuirk]): ujson.Value =
    ujson.Arr.from(set.toVector.map(QuirkWords.of).sorted.map(ujson.Str(_)))

  private def profile(p: Profile): ujson.Value = {
    val o = ref(p.ref, ujson.Obj())
    def put[A](key: String, k: Known[A], word: A => ujson.Value): Unit = k match {
      case Known.Of(value, s) => o(key) = ujson.Obj("value" -> word(value), "source" -> source(s))
      case Known.Unmeasured => ()
    }
    put("strict", p.strict, v => ujson.Str(StrictWords.of(v)))
    put("replay", p.replay, v => ujson.Str(ReplayWords.of(v)))
    put("names", p.names, v => ujson.Str(NameWords.of(v)))
    put("repairs", p.repairs, repairs)
    put("afterResult", p.afterResult, v => ujson.Str(AfterWords.of(v)))
    put("guidance", p.guidance, v => ujson.Str(GuidanceWords.of(v)))
    put("contextLength", p.contextLength, v => ujson.Num(Tokens.value(v).toDouble))
    put("effectiveContext", p.effectiveContext, v => ujson.Num(Tokens.value(v).toDouble))
    put("pricing", p.pricing, pricing)
    put("density", p.density, d => ujson.Num(d.perToken))
    put("quirks", p.quirks, quirks)
    put("priceRise", p.priceRise, v => ujson.Str(RiseWords.of(v)))
    o
  }

  /** `{"first": rates, "steps": [{"past", "rates"}]}`, and `"offPeak": {"peak": [{"days",
    * "from", "until"}], "rates"}` for a price by the hour, each rate a JSON number of USD per
    * million tokens, each day its lower-case English name and each time `HH:MM`.
    */
  private def pricing(p: Pricing): ujson.Value = {
    val o = ujson.Obj(
      "first" -> rates(p.first),
      "steps" -> ujson.Arr.from(
        p.steps.map(s =>
          ujson.Obj("past" -> Tokens.value(s.past).toDouble, "rates" -> rates(s.rates))
        )
      )
    )
    // Written only for a price by the hour, so every other stored form keeps its bytes and every pin its id.
    p.offPeak.foreach(h => o("offPeak") = offPeak(h))
    o
  }

  private val DayWords: Words[DayOfWeek] =
    Words(DayOfWeek.values.toVector, _.name.toLowerCase(Locale.ROOT))

  private def offPeak(h: Pricing.OffPeak): ujson.Value =
    ujson.Obj(
      "peak" -> ujson.Arr.from(
        h.peak.map(k =>
          ujson.Obj(
            "days" -> ujson.Arr.from(
              k.days.toVector.sortBy(_.getValue).map(d => ujson.Str(DayWords.of(d)))
            ),
            "from" -> k.from.toString,
            "until" -> k.until.toString
          )
        )
      ),
      "rates" -> rates(h.rates)
    )

  private def rates(r: Rates): ujson.Value =
    ujson.Obj(
      "input" -> r.input.toDouble,
      "write" -> r.write.toDouble,
      "read" -> r.read.toDouble,
      "output" -> r.output.toDouble
    )

  private def source(s: Source): ujson.Value = s match {
    case Source.Declared(by, on) => ujson.Obj("kind" -> "declared", "by" -> by, "on" -> on.toString)
    case Source.Measured(probe, on, runs, held) =>
      ujson.Obj(
        "kind" -> "measured",
        "probe" -> probe,
        "on" -> on.toString,
        "runs" -> runs,
        "held" -> held
      )
    case Source.Advertised(on) => ujson.Obj("kind" -> "advertised", "on" -> on.toString)
  }

  private def pinned(p: Pinned): ujson.Value = {
    val s = p.settings
    val o = graded(p.grade, ujson.Obj("catalog" -> CatalogVersion.value(p.version)))
    o("assignment") = assignment(p.assignment)
    o("settings") = ujson.Obj(
      "strict" -> StrictWords.of(s.strict),
      "replay" -> ReplayWords.of(s.replay),
      "names" -> NameWords.of(s.names),
      "repairs" -> repairs(s.repairs),
      "afterResult" -> AfterWords.of(s.afterResult),
      "guidance" -> GuidanceWords.of(s.guidance),
      "profiled" -> s.profiled
    )
    // Written only when known, so every pin kept before context lengths keeps its bytes and id.
    s.contextLength.foreach(l => o("settings")("contextLength") = Tokens.value(l).toDouble)
    s.effectiveContext.foreach(l => o("settings")("effectiveContext") = Tokens.value(l).toDouble)
    s.pricing.foreach(p => o("settings")("pricing") = pricing(p))
    s.density.foreach(d => o("settings")("density") = d.perToken)
    if (s.quirks.nonEmpty) o("settings")("quirks") = quirks(s.quirks)
    if (s.priceRise != PriceRise.EndsTurn) o("settings")("priceRise") = RiseWords.of(s.priceRise)
    o
  }

  // Reading.

  private type Fields = collection.Map[String, ujson.Value]

  private def obj(v: ujson.Value, at: String): Either[String, Fields] =
    v.objOpt.toRight(s"$at is not an object")

  private def field(o: Fields, key: String, at: String): Either[String, ujson.Value] =
    o.get(key).toRight(s"$at has no $key")

  private def text(o: Fields, key: String, at: String): Either[String, String] =
    field(o, key, at).flatMap(_.strOpt.toRight(s"$at.$key is not text"))

  private def whole(o: Fields, key: String, at: String, least: Int): Either[String, Int] =
    field(o, key, at).flatMap(
      _.numOpt
        .filter(n => n.isWhole && n >= least && n <= Int.MaxValue)
        .map(_.toInt)
        .toRight(s"$at.$key is not a whole number of at least $least")
    )

  private def date(o: Fields, key: String, at: String): Either[String, LocalDate] =
    text(o, key, at).flatMap(t =>
      scala.util.Try(LocalDate.parse(t)).toOption.toRight(s"$at.$key is not a date (yyyy-mm-dd)")
    )

  private def readRef(o: Fields, at: String): Either[String, ModelRef] =
    for {
      m <- text(o, "model", at)
      model <- ModelId.of(m).toRight(s"$at.model is not a model id: $m")
      upstream <- o.get("upstream") match {
        case None => Right(None)
        case Some(u) =>
          u.strOpt
            .flatMap(Upstream.of)
            .map(Some(_))
            .toRight(s"$at.upstream is not an upstream slug")
      }
    } yield ModelRef(model, upstream)

  private def readAssignment(v: ujson.Value, at: String): Either[String, Assignment] =
    for {
      o <- obj(v, at)
      r <- readRef(o, at)
      max <- whole(o, "maxTokens", at, 1)
      effort <- o.get("effort") match {
        case None => Right(None)
        case Some(e) => EffortWords.read(e, s"$at.effort").map(Some(_))
      }
      replay <- optional(o, "replay", at)(ReplayWords.read)
    } yield Assignment(r, max, effort, replay)

  private def readGrade(o: Fields, at: String): Either[String, Grade] =
    o.get("grade") match {
      case None => Right(Grade.Standard)
      case Some(g) => GradeWords.read(g, s"$at.grade")
    }

  private def readRung(v: ujson.Value, at: String): Either[String, Rung] =
    for {
      o <- obj(v, at)
      grade <- readGrade(o, at)
      a <- readAssignment(v, at)
    } yield Rung(grade, a)

  /** One item, or a list of them, as stored. */
  private def oneOrMore[A](v: ujson.Value, at: String)(
      item: (ujson.Value, String) => Either[String, A]
  ): Either[String, Vector[A]] =
    v.arrOpt match {
      case None => item(v, at).map(Vector(_))
      case Some(items) => sequence(items.toVector.zipWithIndex.map((x, i) => item(x, s"$at[$i]")))
    }

  private def readLadder(v: ujson.Value, at: String): Either[String, Ladder] =
    oneOrMore(v, at)(readRung).flatMap(rs => Ladder.of(rs).left.map(_ => s"$at has no rungs"))

  private def readPolicy(v: ujson.Value): Either[String, Policy] =
    for {
      o <- obj(v, "policy")
      turn <- field(o, "turn", "policy").flatMap(readLadder(_, "policy.turn"))
      summary <- field(o, "summary", "policy").flatMap(readLadder(_, "policy.summary"))
      query <- field(o, "query", "policy").flatMap(readLadder(_, "policy.query"))
      heard <- field(o, "heard", "policy").flatMap(readLadder(_, "policy.heard"))
      dream <- o.get("dream").fold(Right(summary))(readLadder(_, "policy.dream"))
    } yield Policy(turn, summary, query, heard, dream)

  private def readRepairs(v: ujson.Value, at: String): Either[String, Set[ArgRepair]] =
    readSet(v, at, RepairWords)

  private def readQuirks(v: ujson.Value, at: String): Either[String, Set[WireQuirk]] =
    readSet(v, at, QuirkWords)

  private def readSet[A](v: ujson.Value, at: String, words: Words[A]): Either[String, Set[A]] =
    v.arrOpt
      .toRight(s"$at is not a list")
      .flatMap(items =>
        sequence(items.toVector.zipWithIndex.map((w, i) => words.read(w, s"$at[$i]")))
          .map(_.toSet)
      )

  private def readSource(v: ujson.Value, at: String): Either[String, Source] =
    for {
      o <- obj(v, at)
      kind <- text(o, "kind", at)
      s <- kind match {
        case "declared" =>
          for { by <- text(o, "by", at); on <- date(o, "on", at) } yield Source.Declared(by, on)
        case "measured" =>
          for {
            probe <- text(o, "probe", at)
            on <- date(o, "on", at)
            runs <- whole(o, "runs", at, 1)
            held <- whole(o, "held", at, 0)
            _ <- Either.cond(held <= runs, (), s"$at.held is more than its runs")
          } yield Source.Measured(probe, on, runs, held)
        case "advertised" => date(o, "on", at).map(Source.Advertised(_))
        case other => Left(s"$at.kind is not declared, measured or advertised: $other")
      }
    } yield s

  private def readKnown[A](o: Fields, key: String, at: String)(
      value: (ujson.Value, String) => Either[String, A]
  ): Either[String, Known[A]] =
    o.get(key) match {
      case None => Right(Known.Unmeasured)
      case Some(v) =>
        for {
          k <- obj(v, s"$at.$key")
          a <- field(k, "value", s"$at.$key").flatMap(value(_, s"$at.$key.value"))
          s <- field(k, "source", s"$at.$key").flatMap(readSource(_, s"$at.$key.source"))
        } yield Known.Of(a, s)
    }

  private def readProfile(v: ujson.Value, at: String): Either[String, Profile] =
    for {
      o <- obj(v, at)
      r <- readRef(o, at)
      strict <- readKnown(o, "strict", at)(StrictWords.read)
      replay <- readKnown(o, "replay", at)(ReplayWords.read)
      names <- readKnown(o, "names", at)(NameWords.read)
      repairs <- readKnown(o, "repairs", at)(readRepairs)
      after <- readKnown(o, "afterResult", at)(AfterWords.read)
      guidance <- readKnown(o, "guidance", at)(GuidanceWords.read)
      length <- readKnown(o, "contextLength", at)(readLength)
      effective <- readKnown(o, "effectiveContext", at)(readLength)
      priced <- readKnown(o, "pricing", at)(readPricing)
      dense <- readKnown(o, "density", at)(readDensity)
      quirked <- readKnown(o, "quirks", at)(readQuirks)
      rise <- readKnown(o, "priceRise", at)(RiseWords.read)
    } yield Profile(
      r,
      strict,
      replay,
      names,
      repairs,
      after,
      guidance,
      length,
      effective,
      priced,
      dense,
      quirked,
      rise
    )

  /** A pin [[writePinned]] wrote, or the first thing wrong with it, named by its path from
    * `at`.
    */
  def readPinned(v: ujson.Value, at: String): Either[String, Pinned] =
    for {
      o <- obj(v, at)
      version <- text(o, "catalog", at)
      grade <- readGrade(o, at)
      a <- field(o, "assignment", at).flatMap(readAssignment(_, s"$at.assignment"))
      so <- field(o, "settings", at).flatMap(obj(_, s"$at.settings"))
      sat = s"$at.settings"
      strict <- field(so, "strict", sat).flatMap(StrictWords.read(_, s"$sat.strict"))
      replay <- field(so, "replay", sat).flatMap(ReplayWords.read(_, s"$sat.replay"))
      names <- field(so, "names", sat).flatMap(NameWords.read(_, s"$sat.names"))
      repairs <- field(so, "repairs", sat).flatMap(readRepairs(_, s"$sat.repairs"))
      after <- field(so, "afterResult", sat).flatMap(AfterWords.read(_, s"$sat.afterResult"))
      guidance <- field(so, "guidance", sat).flatMap(GuidanceWords.read(_, s"$sat.guidance"))
      profiled <- field(so, "profiled", sat).flatMap(
        _.boolOpt.toRight(s"$sat.profiled is not true or false")
      )
      length <- optional(so, "contextLength", sat)(readLength)
      effective <- optional(so, "effectiveContext", sat)(readLength)
      priced <- optional(so, "pricing", sat)(readPricing)
      dense <- optional(so, "density", sat)(readDensity)
      quirked <- optional(so, "quirks", sat)(readQuirks)
      rise <- optional(so, "priceRise", sat)(RiseWords.read)
    } yield Pinned(
      CatalogVersion(version),
      grade,
      a,
      Settings(
        strict,
        replay,
        names,
        repairs,
        after,
        guidance,
        profiled,
        length,
        effective,
        priced,
        dense,
        quirked.getOrElse(Set.empty),
        rise.getOrElse(PriceRise.EndsTurn)
      )
    )

  /** `key`'s value read by `value`, `None` when it is absent. */
  private def optional[A](o: Fields, key: String, at: String)(
      value: (ujson.Value, String) => Either[String, A]
  ): Either[String, Option[A]] =
    o.get(key) match {
      case None => Right(None)
      case Some(v) => value(v, s"$at.$key").map(Some(_))
    }

  /** What [[pricing]] wrote, `offPeak` absent read as none, or why not: a rate that is no
    * number or below 0, a day or time of day that is none, or a step or `offPeak` that
    * [[Pricing.of]] refuses.
    */
  private def readPricing(v: ujson.Value, at: String): Either[String, Pricing] =
    for {
      o <- obj(v, at)
      first <- field(o, "first", at).flatMap(readRates(_, s"$at.first"))
      steps <- field(o, "steps", at).flatMap(
        _.arrOpt
          .toRight(s"$at.steps is not a list")
          .flatMap(items =>
            sequence(items.toVector.zipWithIndex.map { (s, i) =>
              val sat = s"$at.steps[$i]"
              for {
                so <- obj(s, sat)
                past <- field(so, "past", sat).flatMap(readLength(_, s"$sat.past"))
                r <- field(so, "rates", sat).flatMap(readRates(_, s"$sat.rates"))
              } yield Pricing.Tier(past, r)
            })
          )
      )
      offPeak <- optional(o, "offPeak", at)(readOffPeak)
      p <- Pricing.of(first, steps, offPeak).left.map(why => s"$at: $why")
    } yield p

  private def readOffPeak(v: ujson.Value, at: String): Either[String, Pricing.OffPeak] =
    for {
      o <- obj(v, at)
      peak <- field(o, "peak", at).flatMap(
        _.arrOpt
          .toRight(s"$at.peak is not a list")
          .flatMap(items =>
            sequence(items.toVector.zipWithIndex.map((p, i) => readPeak(p, s"$at.peak[$i]")))
          )
      )
      rates <- field(o, "rates", at).flatMap(readRates(_, s"$at.rates"))
    } yield Pricing.OffPeak(peak, rates)

  private def readPeak(v: ujson.Value, at: String): Either[String, Pricing.Peak] =
    for {
      o <- obj(v, at)
      days <- field(o, "days", at).flatMap(
        _.arrOpt
          .toRight(s"$at.days is not a list")
          .flatMap(items =>
            sequence(
              items.toVector.zipWithIndex.map((d, j) => DayWords.read(d, s"$at.days[$j]"))
            )
          )
      )
      from <- field(o, "from", at).flatMap(readTime(_, s"$at.from"))
      until <- field(o, "until", at).flatMap(readTime(_, s"$at.until"))
    } yield Pricing.Peak(days.toSet, from, until)

  private def readTime(v: ujson.Value, at: String): Either[String, LocalTime] =
    v.strOpt
      .flatMap(s => scala.util.Try(LocalTime.parse(s)).toOption)
      .toRight(s"$at is not a time of day, as HH:MM")

  /** Rates as JSON numbers, read as their decimal digits (`BigDecimal(d.toString)`, as
    * `OpenRouterJson` reads a cost), so `0.1` is 0.1 exactly.
    */
  private def readRates(v: ujson.Value, at: String): Either[String, Rates] = {
    def rate(o: Fields, key: String) =
      field(o, key, at).flatMap(
        _.numOpt.map(d => BigDecimal(d.toString)).toRight(s"$at.$key is not a number")
      )
    for {
      o <- obj(v, at)
      input <- rate(o, "input")
      write <- rate(o, "write")
      read <- rate(o, "read")
      output <- rate(o, "output")
      r <- Rates.of(input, write, read, output).left.map(why => s"$at: $why")
    } yield r
  }

  /** A context length: a whole number of tokens above 0. */
  private def readLength(v: ujson.Value, at: String): Either[String, Tokens] =
    v.numOpt
      .filter(n => n > 0 && n == math.floor(n))
      .map(n => Tokens(n.toLong))
      .toRight(s"$at is not a whole number of tokens above 0")

  /** A density: characters a token, a finite number above 0. */
  private def readDensity(v: ujson.Value, at: String): Either[String, Density] =
    v.numOpt.toRight(s"$at is not a number").flatMap(Density.of(_).left.map(why => s"$at: $why"))

  private def readPins(v: ujson.Value, at: String): Either[String, Pins] =
    oneOrMore(v, at)(readPinned).flatMap(ps => Pins.of(ps).left.map(_ => s"$at has no pins"))
}
