package grit.models

import java.time.Instant

import grit.core.clock.Clock
import grit.core.message.Message
import grit.core.model.{Catalog, Pinned, Pricing}
import grit.core.provider.{Delta, ModelRequest, Models, Provider, ProviderError}

/** `inner`, each reply's cost replaced by what `pricing` bills a call started at the instant
  * `clock` read before the request was sent ([[Pricing.startedAt]]). For a pin whose pricing
  * has off-peak rates; any other pin's provider is used as it is ([[PricedByStart.over]]).
  */
final class PricedByStart(inner: Provider^, pricing: Pricing, clock: Clock^) extends Provider {

  def complete(request: ModelRequest): Either[ProviderError, Message.Assistant] = {
    val started = clock.now()
    inner.complete(request).map(PricedByStart.repriced(_, pricing, started))
  }

  override def stream(
      request: ModelRequest,
      onDelta: Delta => Unit
  ): Either[ProviderError, Message.Assistant] = {
    val started = clock.now()
    inner.stream(request, onDelta).map(PricedByStart.repriced(_, pricing, started))
  }
}

object PricedByStart {

  /** `reply`, its cost what `pricing` bills its usage for a call started at `started`. */
  def repriced(reply: Message.Assistant, pricing: Pricing, started: Instant): Message.Assistant =
    reply.copy(usage = Pricing.priced(reply.usage, Some(pricing.startedAt(started))))

  /** `models`, the provider of a pin whose pricing has off-peak rates priced by the instant
    * `clock` reads as each call starts; every other pin's provider is `models`' own, itself.
    */
  def over(models: Models^, clock: Clock^): Models^ = new Models {
    def catalog(): Either[String, Catalog] = models.catalog()
    def provider(pinned: Pinned): Provider^ = {
      val own = models.provider(pinned)
      // A match, not a fold: a lambda building the wrapper does not type (docs/capture-checking.md).
      pinned.settings.pricing.filter(_.offPeak.nonEmpty) match {
        case Some(pricing) => new PricedByStart(own, pricing, clock)
        case None => own
      }
    }
  }
}
