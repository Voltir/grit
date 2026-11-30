# grit.slack

Implements `ServedEdge` and `CatchUp`, each its workspace's attester over a `RealmSource` of
its own, and serves `slack_post` as a `Hosted` (what a
deployment can supply: [`docs/extending.md`](../../docs/extending.md#extension-points)).

The Slack edge (ADR 0060): with rooms, a channel's top level is one conversation and each
thread under it another; before rooms, and in a person's direct message with grit, a thread
is a conversation. Each is brought into the engine and answered through Postgres alone (ADR
0002). The Slack SDK's quarantine (STYLE rule 8):
`com.slack.*` is named in `client/SocketSlack.scala` and nowhere else in grit, and the law's
`only-slack-imports-*` rules hold it there. Depends on `grit.core`, `grit.prose` and
`grit.edge` (whose `Server` serves `slack_post`), never the turn
(`slack-names-core-prose-and-edge`).

Its types are the code's (`scripts/scout area edge`); this file holds the package order, what
the edge does that its signatures cannot say, and what the Slack app needs.

In dependency order:

- **`event`**: what Slack says, as grit reads it, live or listed from a channel's history under
  the same rules. A message's author is a user of their own team (its `user_team`, else its
  `team`, else the installing workspace), so a user of a workspace sharing a channel is never
  spelled as one of grit's. A message's writer is a person, or an app (it has a `bot_id`) by
  its bot and its bot user when Slack names one; an app's message is read as a person's, but
  grit's own, known by its bot user or its bot. A group direct message is ignored. Imports
  nothing in slack.
- **`text`**: Slack's text, both ways: a message as grit stores it, always read into prose and
  written as markdown (its blocks and attachments when it has any grit reads, tables included,
  else its mrkdwn text; mentions and links as names; cut past `Incoming.MaxChars`, whoever
  wrote it), and a reply's prose as rich-text posts, a
  table and a chart as Slack's own, within Slack's limits.
  ← `event`
- **`client`**: the `Slack` trait, as grit uses Slack, and `SocketSlack`, the SDK over Socket
  Mode behind it. A listing (a channel's history, a thread's replies, its root) is read as
  Slack's own JSON through the SDK's raw call, never its `Message` model, which drops blocks
  it does not know (a table), so a listed message keeps what a live one has. A user's standing is read by one function for `users.info` and `users.list`
  alike: a full member of the team asked about (not a guest, a member of another organisation,
  a bot or an app, invited or deactivated), with the address Slack verified when the app may
  read emails; a program the team installed when a bot or an app's user of that team, not
  deactivated; outside otherwise, and when Slack knows no such user. ← `event`, `text`
- **`edge`**: `SlackEdge`, the edge itself, over core's traits and a `Slack`.
  - **Membership** (ADR 0033): it hears every channel its bot is a member of, changed only by
    what `grit.core.edge.Joins` returns. At open it reconciles with Slack's list; joins and
    leaves are recorded as they happen, ordered by when. A message from a channel not recorded
    a member asks Slack once: the join is recorded first, as of the message, when the bot is in
    it, the message ignored when not, and left for Slack to send again when Slack cannot be
    asked. A join is recorded with the channel's access as Slack reports it and its inviter's
    account, checked first (`Attesting.before`); a join Slack says the bot is no longer in is
    not recorded. A channel left or removed from is not heard from then. The review's
    channel is never a member, and nothing said there is heard.
  - **Backfill**: what was said before a join is heard within a `Backfill`, less what the inbox
    has recorded, each message at its own time and never answered, since a past message keeps
    no reply address. A join whose inviter is no full member, made while the day's spend is
    over the cap, or after a day's joins were backfilled, is marked done unheard, and why is
    logged. Served, backfills run one join at a time on a thread of their own: those pending at
    open (found then, or left by a crash or a close) as it opens, and each join after from the
    next delivery; closing waits
    for one under way at most `Backfill.StopWithin`, and one cut short resumes at the next open.
  - **Turns**: a message in a member channel is a turn of its thread's conversation when it
    mentions grit (in its text, or in its blocks alone, as an app's report may) or is in a
    thread whose root did; otherwise it is heard, an entry with no
    turn. With rooms (`Conversations.PerRoom`), a top-level message is recorded in its channel's
    top level (`Origin.Room`), skipped when a thread recorded before rooms heard it; a reply in
    a thread recorded before rooms in that thread, addressed as there; any other reply in its
    own thread (`Origin.Thread`), addressed when its root, a top-level message, was. Each reply
    is posted in its thread once, found again by its tag after a crash. A
    message is marked `:eyes:` while grit works on it, until its reply is posted or its turn
    ends with nothing to post. A thread under a `slack_post` post begins with that post, read
    from Slack and recorded as the conversation's opening, made by the call its tag names, so
    its windows show the turn that asked for it. Any other root not yet recorded (posted while
    grit was not running) is heard first, by its own writer, as backfill hears it: dated when
    it was said, never answered; with rooms, in its channel's top level. When Slack cannot be
    asked for the root, or grit cannot read it, the message is recorded without it, which is
    said.
  - **`slack_post`**: served at `service:slack` within one rate across all channels, a writing
    tool (ADR 0031): each channel is offered under its name, with and without `#`, at its own
    place, so a turn is offered only the channels its room may write to, and a quiet room is
    written to by no one. The edge advertises its channels again at the next delivery after a
    join, a leave, a room made quiet or not through its slash command, or a turn delivered whose
    ask it showed as a card (one made quiet elsewhere is seen at the next such change), and the
    rate's count carries across.
  - **Review**: a review's place must be a channel of the bot's own team, or the edge does not
    open. A prompt names the message's channel and permalink alone, never its text, a draft's,
    why it was picked or what either gate decided, so the rater answers cold. A crash between
    posting a prompt and keeping it posts it again. Only the rater's reactions, and only the
    three verdict emoji, are kept (a skin tone ignored), each replacing the verdict standing;
    removing the reaction that stands withdraws it. Any other reaction is ignored. A deployment adds other reviews after triage's
    (`Prompting`, by `SlackReview.also`), over a plugin's documents put up for review: each is
    read for the review's place (`Subject.Room`), its prompt links a conversation it names by
    its thread when the thread is this workspace's, and it is posted and kept only while the
    place is written at a label dominating the document's, rechecked as it is posted.
  - **Attesting** (ADR 0071): the edge is its workspace's attester. An author is attested
    through core's `Attesting.before` unless Slack answered for them within a minute; one Slack
    cannot answer for and never has is not recorded, so Slack sends the message again, and a
    backfill stops there. A change Slack reports to a user asks Slack again
    (`Attesting.changed`). The edge holds no answer, clock or domain of its own: when to ask,
    and which addresses count, are core's. How a deployment trusts the edge:
    [`docs/extending.md`](../../docs/extending.md) (Identities).
  - **Asks** (ADR 0017): a running turn's gated call that asks first is shown to the turn's
    asker alone, as an ephemeral card in its thread, read for that turn and never in the public
    pass that finds the turns, once per process. Each ask is first posted to the thread as a
    visible reply naming the asker ("Waiting for @… to approve or cancel this; the buttons are
    shown only to them, in this thread."), once per ask under a tag; a restart shows the card
    again but not that reply. Slack keeps an ephemeral message only in the client it was shown
    in, so a card is gone once its asker reloads Slack, and a card past its time still shows its
    buttons until clicked. A click is acknowledged at once and answered on
    a thread of its own, as its clicker's: Apply lets the call run and Cancel declines it, and
    the card is rewritten in place to say so, or to say it expired; a clicker who is not the
    asker is told, beside it, who alone may answer.
  - **Slash command**: acknowledged at once and run on a thread of its own, through core's
    `Administration`, as its asker's, in its room (its channel's, member or not, or from any
    direct message the asker's own direct room), answered to them alone. Any other command is
    ignored. The edge hands core words and accounts; it never sees a transaction or a label's
    parts.

  ← `client`, `text`, `event`

**Direct messages.** A person's message in their direct message with grit's bot is recorded
as a mention is, as a turn of its thread's conversation in their
direct room (`Origin.Direct`), which is labelled at their clearance and read only there (ADR
0071); a message in a thread begun when they were cleared for more is answered once with
`InboxError.SealedReply` and not recorded. Group direct messages are not heard, and direct
messages are never backfilled. App Home's Messages tab must be on, with "Allow users to send
messages", or no one can write to the bot.

**The Slack app.** Socket Mode, with an app-level token (`SLACK_APP_TOKEN`, scope
`connections:write`) and a bot token (`SLACK_BOT_TOKEN`) with these scopes, each for what the
edge calls or is sent:

- `app_mentions:read`, `channels:history`, `groups:history`, `im:history`: the messages it is
  sent (events `app_mention`, `message.channels`, `message.groups`, `message.im`), and a
  thread's replies and a channel's history read back (a thread's root, its own post found
  again by its tag, a backfill);
- `channels:read`, `groups:read`, `im:read`: what a conversation is, and its name, and which
  channels the bot is in (`users.conversations`), and its joins and leaves (events
  `member_joined_channel`, `member_left_channel`, `channel_left`, `group_left`);
- `chat:write`: its replies, refusals, `slack_post`'s posts, a review's prompts and an ask's
  cards (`chat.postEphemeral`);
- `reactions:read`, `reactions:write`: a rater's reactions (events `reaction_added`,
  `reaction_removed`), and the `:eyes:` mark and a prompt's reactions it adds and removes;
- `users:read`, `users:read.email`: who an author is (a person's or a bot user's `users.info`,
  an app's bot's `bots.info`), and whether a full member or an app, for the names
  windows show and for attesting (event `user_change`); without `users:read.email` no account is
  linked to another by email;
- `commands`: its slash command, registered under the name the deployment gives it (Socket
  Mode needs no request URL), with "Escape channels, users, and links sent to your app" on, so
  a person it names arrives as a mention; its usage hint may list what its `help` answers
  (`Command.Usage`).

Interactivity & Shortcuts must be on (Socket Mode needs no request URL), or a click on an
ask's card never reaches grit, and the ask waits until its time runs out.

A scope added takes effect only once the app is reinstalled to the workspace.

**The daily cap.** `grit serve` takes new messages until the day's recorded spend reaches
`GRIT_DAILY_USD` ($1.00 when unset); a message after that is not recorded, and its thread is
told, once, that grit can't take new messages right now (`Budget.Refusal`, which names no
cost). It is checked only as a message arrives, so a day can end above the cap by what the
turns already running spend (each up to `GRIT_TOOL_ROUNDS` model calls of about
`GRIT_WINDOW_TOKENS` in and `GRIT_MAX_TOKENS` out) and a closing summary per period they end.
A call its provider does not price counts as nothing: under such a provider the cap is never
reached, and `grit serve` says so at start. Days begin at this machine's midnight; OpenRouter
counts its own daily figure in UTC. A join's backfill is checked once, as it starts: one
started under the cap hears up to its `Backfill`'s messages, each triaged by one classifier
call, which the recorded spend does not count, as for any message heard, and each thread it
begins closed once, whose closing summary it does count.

No source file sits at the module's root, and the test tree mirrors it.
