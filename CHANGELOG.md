# Revision history for servant-event-stream

## 0.5.0.0 -- 2026-12-17

This release brings the client and the encoder in line with the
[WHATWG SSE spec](https://html.spec.whatwg.org/multipage/server-sent-events.html).
It changes no types, so code that compiles with 0.4 still compiles, but it can
behave differently. See the
[upgrading guide](https://github.com/bflyblue/servant-event-stream/blob/main/docs/upgrading-from-0.4.md).

Breaking changes to the client:

* **Breaking**: Reject a response whose `Content-Type` is not
  `text/event-stream`, or is missing. This throws `UnsupportedContentType` or
  `InvalidContentTypeHeader` in `IO`. For a server that sends the wrong type, use
  `StreamGet ServerEventFraming EventStream` in place of `ServerSentEvents`.
* **Breaking**: Give no event for a block without a `data:` field. An event with a
  name but no `data:` line, such as a bare `event: done`, is now skipped.
  Keepalive comments no longer end a typed stream. An `id:` or `retry:` sent
  without data is added to the next event.
* **Breaking**: Give an event without an `id:` field the last id that the stream
  sent.
* **Breaking**: Discard an event that the end of the stream cuts off. A server must
  send a blank line after its last event.

Breaking changes to the encoder:

* **Breaking**: Keep a trailing newline in `eventData`. It used to be lost.
* **Breaking**: `commentEvent` and `retryEvent` no longer send an empty `data:`
  field, which made browsers fire an empty `message` event.

Fixes:

* Ignore extra blank lines in a received stream. They used to end the stream with
  an error.
* Strip a byte order mark only from the start of a received stream, not from
  every event.
* Give events from a stream with CR line endings without waiting for more input.
* Accept lines that end in a lone CR in `decodeServerEvent`.
* Decode an empty `event:` field as `Nothing`, which means the same as no field.
* Limit a received `retry:` that is too large for a `Word` to `maxBound`. It used
  to wrap around.
* Send a lone CR in `eventData` as a line break. It used to be deleted.
* Remove the `Failed reading: ` prefix from the text of a decoding error in a
  stream.
* Document what the client leaves to the caller: unknown event types,
  reconnecting, and checking for UTF-8.

## 0.4.0.3 -- 2026-12-16

* Allow `aeson` 2.3 in the library and test suite.

## 0.4.0.2 -- 2026-12-03

* Allow `base` 4.22 (GHC 9.14).
* Allow `QuickCheck` 2.16 through 2.18 in the test suite.

## 0.4.0.1 -- 2026-03-01

* Fix haddock markup in module header (`t'JsonData'` rendered literally).

## 0.4.0.0 -- 2026-02-27

* **Breaking**: Add `eventComment` and `eventRetry` fields to `ServerEvent`.
  Existing code using the `ServerEvent` constructor must add the new fields,
  e.g. `ServerEvent typ eid dat Nothing Nothing`.
* **Breaking**: Drop `charset=utf-8` from the `Accept` instance. The content
  type is now `text/event-stream` (no parameters), matching the WHATWG spec.
* **New dependency**: `aeson` (for JSON helpers).
* **New dependency**: `servant-client-core` (for `HasClient` instances).
* Add `serverEvent` convenience constructor matching the old 3-field API for easy migration.
* Add `dataEvent` convenience constructor for simple data-only events.
* Add `commentEvent` convenience constructor for heartbeat keepalives.
* Add `retryEvent` convenience constructor for setting client reconnection delay.
* Export `encodeServerEvent` for direct use outside of Servant.
* Add `FromServerEvent` typeclass and `decodeServerEvent` for parsing SSE events.
* Add `MimeUnrender EventStream` and `FramingUnrender ServerEventFraming` instances
  for consuming SSE streams.
* Add `HasClient` instances for `ServerSentEvents` and `PostServerSentEvents`,
  enabling client-side SSE consumption via `servant-client`.
* Add `PostServerSentEvents` combinator for POST SSE endpoints (e.g. OpenAI's
  streaming API), with `HasServer`, `HasClient`, and `HasForeign` instances.
* Add `JsonData` newtype for deriving `ToServerEvent` and `FromServerEvent` via
  JSON encoding using `DerivingVia`.
* Add `jsonEvent` helper to construct events with JSON-encoded data payloads.
* Add `jsonData` helper to decode JSON from an event's data field.
* Strip leading UTF-8 BOM from SSE input, per the WHATWG spec.
* Export `ServerEventFraming` (needed for `StreamPost` SSE endpoints).
* Always emit at least one `data:` field, even when `eventData` is empty.
  Previously, empty data produced no output and the event was silently
  dropped by clients.
* Sanitize `eventType`, `eventId`, and `eventComment` by stripping CR and LF
  characters to prevent malformed SSE output.
* Strip NULL characters from `eventId` (the SSE spec silently ignores ids
  containing NULL).

## 0.3.2.1 -- 2026-02-27

* Add guard space after colon in SSE field encoding. Without it, field values
  starting with a space lost their leading space because the SSE spec strips
  exactly one leading space from field values. (Issue #16)
* Add unit tests for `encodeServerEvent`.

## 0.3.2.0 -- 2026-02-23

* Support GHC 8.6 through 9.12 (base 4.12 to 4.21).
* Remove redundant `Typeable` deriving to fix `-Wderiving-typeable` warning on GHC 9.12+.
* Add CI test matrix for GHC 8.6, 8.10, 9.2, 9.8, 9.12.

## 0.3.1.1 -- 2026-02-23

* Constrain base bounds in test suite to match library.

## 0.3.1.0 -- 2025-08-21

* Qualify `servant` imports so that `ServerSentEvents` added in `servant-0.20.3.0` does not conflict with ours. (Issue #12)

## 0.3.0.0 -- 2024-09-05

* Breaking changes to the API.

    Event streams are implemented using servant's 'Stream' endpoint. You should
    provide a handler that returns a stream of events that implements
    'ToSourceIO' where events have a 'ToServerEvent' instance.

    Example:

    > type MyApi = "books" :> ServerSentEvents (SourceIO Book)
    >
    > instance ToServerEvent Book where
    >   toServerEvent book = ...
    >
    > server :: Server MyApi
    > server = streamBooks
    >   where streamBooks :: Handler (SourceIO Book)
    >         streamBooks = pure $ source [book1, ...]

## 0.2.1.0 -- 2021-04-21

* Import `Data.Semigroup` for base < 4.11.0

## 0.2.0.0 -- 2021-04-20

* `Servant.EventStream` was moved to `Servant.API.EventStream` to adhere existing [upstream layout](https://hackage.haskell.org/package/servant-0.18.2/docs/Servant-API-Stream.html).

## 0.1.0.0 -- 2018-04-30

* First version. Released on an unsuspecting world.
