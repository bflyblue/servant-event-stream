# Upgrading from 0.4 to 0.5

0.5 follows the
[WHATWG SSE spec](https://html.spec.whatwg.org/multipage/server-sent-events.html)
more closely. No types changed, so the compiler will not point out what is
different. Check these points:

| If you... | Check |
|---|---|
| consume a stream from any server | [the content type](#the-client-rejects-the-wrong-content-type) |
| wait for a named event such as `done` | [events without data](#events-without-data-are-skipped) |
| read `eventId` | [ids](#events-keep-the-last-id) |
| wrote the server that you consume | [the last event](#an-unfinished-last-event-is-discarded) |
| send data that can end in a newline | [newlines](#newlines-in-data-are-kept) |
| use `commentEvent` or `retryEvent` | [comments](#comments-and-retries-send-no-data) |

## Receiving events

### The client rejects the wrong content type

This is the change most likely to affect you. The client now accepts a response
only if its `Content-Type` is `text/event-stream`. Parameters such as
`charset=utf-8` are fine. 0.4 did not look at the header, so it also accepted
servers that send events as `text/plain`, or with no content type at all.

Without this check, an HTML login or error page sent with status 200 looked like a
stream with no events.

**What you will see.** The request throws a `ClientError` as an exception:

```
UnsupportedContentType text/plain (Response {responseStatusCode = Status {statusCode = 200, ...
```

It is thrown in `IO`, so it is not the `Left` that `withClientM` gives you. Catch
it with `try` or `catch`. A missing header is reported as
`application/octet-stream`.

**How to check a server before you upgrade:**

```bash
curl -sN -D - -o /dev/null --max-time 5 https://example.com/events
```

**What to do.** Fix the server if you can, as browsers reject it too. If you
cannot, use servant's own stream combinator for that endpoint. It parses events in
the same way, but does not check the content type:

```haskell
-- checks the content type
type Events = "events" :> ServerSentEvents (SourceIO MyEvent)

-- does not
type Events = "events" :> StreamGet ServerEventFraming EventStream (SourceIO MyEvent)
```

For `PostServerSentEvents`, use `StreamPost` in the same way. `StreamGet` and
`StreamPost` come from `Servant.API`.

### Events without data are skipped

The client gives an event only if it has a `data:` line, as a browser does.

Some servers end a stream with a name and nothing else:

```
event: done

```

0.4 gave you this event. 0.5 skips it, with no error. If your code waits for it,
use the end of the stream instead, or change the server to send an empty `data:`
line. A server that uses this library already does.

The same change means that keepalive comments no longer reach `fromServerEvent`.
In 0.4 they ended the stream for most typed clients. If your instance has a case
that ignores them, you can remove it.

An `id:` or `retry:` sent without data is not lost. It is added to the next event.

### Events keep the last id

`eventId` is now the last id that the stream sent, even if this event has no `id:`
field of its own. It is the value to send as `Last-Event-ID` when you reconnect. If
you used `Nothing` to detect an event with no `id:` field, that no longer works.

`decodeServerEvent` sees only one event, so it is not affected.

### An unfinished last event is discarded

An event is complete only after a blank line. 0.4 also gave you an event that the
end of the stream had cut off, with part of its data. 0.5 discards it.

If a server does not send a blank line after its last event, you no longer receive
that event.

## Sending events

### Newlines in data are kept

`dataEvent "hello\n"` used to arrive as `"hello"`. It now arrives as `"hello\n"`.
Remove any workaround that adds an extra newline. Data from `jsonEvent` is not
affected.

A lone CR in data now arrives as a newline. It used to be deleted.

### Comments and retries send no data

`commentEvent` and `retryEvent` no longer send an empty `data:` line. Browsers
fired an empty `message` event for each one.

If a browser client counts those messages as a heartbeat, send a named event
instead:

```haskell
serverEvent (Just "ping") Nothing ""
```

## Other fixes

These should need no change to your code. See the [changelog](../CHANGELOG.md) for
the full list.
