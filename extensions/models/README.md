# grit.models

Implements `Provider` and `Classifier` (what a deployment can supply:
[`docs/extending.md`](../../docs/extending.md#extension-points)).

Models behind `grit.core`'s traits: `Provider`s (`StubProvider`, which calls nothing, and,
required to call a tool, calls its first; `OpenRouterProvider`; and `AnthropicProvider`, over a `MessagesApi` in Anthropic's wire format
directly, Anthropic's or DeepSeek's, both over `ProviderHttp`; `CatalogModels` calls each pin through the one its
upstream names, with its key from `Keys`) and `Classifier`s
(`JevClassifier`, over typesafe.ai's Jev, which answers choices, yes/no questions and scores,
each choice and score with the confidence Jev reported; and `StubClassifier`, which answers
from markers in the message for tests and the gate, as `StubClassifier.answers` says: a
score's level by `~level:N`, 0 the first); and the `Seed`, the catalog checked in at `resources/catalog.json` (`grit.core.model`'s policy and
profiles), which `OpenRouterConfig.policy` overrides per run from the environment. Its
`quirks` are each upstream's own documented wire (Z.AI's thinking guide, pi's compat table);
whether OpenRouter forwards GLM's `thinking` object to Z.AI is not yet seen in a reply. A
quarantine module (STYLE rule 8) once it holds an HTTP client, and subject to the classified
boundary: nothing leaves the machine unless its destination is approved.

DeepSeek bills by the hour: its peak rates 01:00–04:00 and 06:00–10:00 UTC, Monday to Friday, and
half of every rate at other hours. The seed states both, and a call is priced at the instant its
request was sent (DeepSeek's docs do not say whether a call is timed by its start or its end).
Chinese public holidays are not modelled: a holiday is priced at peak, so a recorded cost
overcounts it, never undercounts.

Where a model call may go: [ADR 0031](../../docs/decisions/0031-a-write-out-of-grit-names-its-place-every-party-grit-sends-to-is-cleared-and-every-model-call-goes-to-a-cleared-pair-or-is-not-made.md).
