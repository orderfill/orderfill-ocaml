# orderfill

Trade your own MetaTrader account from anywhere, using canonical symbol names.

```ocaml
open Orderfill

let () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let client = Client.create ~sw ~env ~token:(Sys.getenv "ORDERFILL_API_KEY") () in
  let connected = ok_exn (Client.connect client ~login ~password ~server ()) in
  let account = Connected.handle connected in

  let order = ok_exn (Account.place_order account ~symbol:"XAUUSD" ~side:Buy ~volume:0.1 ()) in
  print_endline order.message;

  let ticks = ok_exn (Connected.ticks connected "XAUUSD") in
  Feed.on ticks (fun tick -> Printf.printf "%.2f %.2f\n%!" tick.bid tick.ask);
  Eio.Time.sleep env#clock 60.;
  Client.close client
```

`Client.connect` adds the account (the same login again is the same account, never a
duplicate) and waits until it can trade: a cold start takes 20-40 seconds, a refused login
fails at once with `Login_failed`, and past `~timeout` (default 120 s) it fails with
`Timeout`. What it returns, a `Connected.t`, gives you every account call through
`Connected.handle`, its live feeds, and its state. The feeds share one WebSocket per client,
which reconnects and resubscribes by itself; `Client.close` stops everything.

`XAUUSD` does not exist on Exness; their symbol is `XAUUSDm`. Other brokers add `.p`, `.raw`
or a prefix. You write `XAUUSD` and OrderFill translates it against the symbols your account
actually has, which is the only list that is ever complete: availability differs between two
accounts on the *same* server, because it depends on the account's group.

Built on [Eio](https://github.com/ocaml-multicore/eio) for OCaml 5: plain, direct code with
no callbacks and no monads. Every call returns `(value, Orderfill.Error.t) result`;
`Orderfill.ok_exn` turns one into a value or an exception, which is handy in scripts.

## Your first OCaml program

New to OCaml? Three commands set a machine up (macOS shown; Linux has `opam` in its package
manager):

```sh
brew install opam
opam init
opam install dune ocaml-lsp-server ocamlformat utop
```

In VS Code, install the "OCaml Platform" extension for types on hover and errors as you type.
Then make a project:

```sh
dune init project mybot && cd mybot
```

Put this in `bin/dune`:

```dune
(executable
 (name main)
 (libraries orderfill eio_main))
```

And this in `bin/main.ml`:

```ocaml
open Orderfill

let () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let client = Client.create ~sw ~env ~token:(Sys.getenv "ORDERFILL_API_KEY") () in
  let account = Client.account client (Sys.getenv "ACCOUNT_ID") in
  (match Account.quote account "EURUSD" with
  | Ok quote -> Printf.printf "EURUSD %f / %f\n" quote.bid quote.ask
  | Error error -> prerr_endline (Error.to_string error));
  Client.close client
```

Run it with `dune exec mybot`. `utop` is a prompt for trying a line of OCaml at a time, and
`dune build --watch` rebuilds as you save.

## Things worth knowing

**Every call that changes the account carries an idempotency key.** The client makes one if
you do not. If a connection drops and it retries, the same key returns the first result
rather than acting twice. Pass your own with `~key:"…"` if you retry across restarts of your
program.

**Orders use the open socket automatically.** `Client.connect` opens the client's one socket,
and a connected account sends its trades over it once it is up. If the socket drops or times
out mid-call, the same call goes over REST with the same idempotency key, so it is never
placed twice. `Client.create ~transport:Rest` turns the socket off; `Client.account client id`
and all reads always use REST.

**Retries are only where they help.** Rate limits and server errors are retried with backoff,
honouring `Retry-After`. Refusals are not: the answer would not change. `Error.retryable`
tells you which is which.

**Errors carry a hint.** `Error.hint` says what to do. When a symbol is refused, it names the
call that lists the valid ones.

**Check `Connected.notice` after connecting.** `Some` means the account was saved but cannot
connect yet. Show it to your user. `Connected.created` is false when the login was already
there.

**`ok = false` on an order result is the broker declining**, with its reason in `message`.
It is an `Ok`, not an `Error`: the request worked and the broker answered.

**A cold account takes 20-40 seconds** while it logs in; `connect` waits for it, and the
client's 90-second request timeout allows for it.

**Use a client from the domain that created it.** Fibers are fine, and are how you do many
things at once; a second domain needs its own client.

## Speed

The client is compiled to native code and does as little as it can per call:

- one HTTPS connection is kept open and reused, so a call pays no new handshake (measured
  against the hosted API: about 1 s for the first call, about 0.17 s for each one after);
- orders go over the socket that is already open;
- answers are read by decoders generated at compile time.

`dune exec --profile release test/bench.exe` measures what the client itself adds, against a
server on the same machine that answers at once. On an Apple M-series laptop: about 0.15 ms
for an order, round trip included, and 2 µs to read an order result. The broker and the
network are most of an order's time; `order.timings` on every result shows where the rest went.

## Feeds and state

```ocaml
let positions = ok_exn (Connected.stream connected Positions) in   (* position list Feed.t: the whole open set per update *)
let fills = ok_exn (Connected.stream connected Executions) in      (* execution Feed.t *)
let orders = ok_exn (Connected.stream connected Orders) in         (* order list Feed.t *)
let balance = ok_exn (Connected.stream connected Account) in       (* account_snapshot Feed.t *)
let every = ok_exn (Connected.ticks connected ~latest:false "EURUSD") in
```

Read a feed with `Feed.next` in a loop, or give it a listener with `Feed.on`. `Feed.next` is
`None` once the feed is stopped (`Feed.stop`) or the server ends it for good (account
deleted, login refused). Tick feeds keep only the newest unread tick while you are busy;
`~latest:false` keeps every one, up to 1,000. After a reconnect the server sends the current
positions, orders and balance first, so nothing that changed while the connection was down is
missed; an executions feed reads the fills it missed over REST, without repeats. An exception
from a `Feed.on` listener goes to `Feed.on_error` and never breaks the feed.

`Connected.state` is `Connecting`, `Ready`, `Degraded` (OrderFill is reconnecting the account
to its broker), `Reconnecting` (your connection is down), `Stale` or `Failed`.
`Connected.on_state` hears every change. A tick feed silent for 60 s while the account is
ready is subscribed again (`Client.create ~stale_after`).

The socket sends nothing for 60 s only when it is dead: it is closed and reopened. Reconnects
go on until `Client.close`, with full jitter from 0.5 s doubling to a 30 s cap; a rejected
key is the one thing not retried. Calls over the socket fail with `Timeout`.

## Reference

Every function is an operation in the OrderFill API contract, under the same name as in every
official SDK, in OCaml's case. Optional arguments are labelled (`?stop_loss_pips`), and a
function whose last argument would be optional ends in `()`.

**Brokers** (no key needed): `Client.Brokers.list client ?q ()`, `.servers client slug`,
`.resolve client server`.

**Accounts**

| Call | What it does |
|---|---|
| `Client.connect client ~login ~password ~server ()` | Add the account and wait until it can trade. Optional: `?platform`, `?label`, `?chart_symbol`, `?transport`, `?symbol_map`, `?wait`, `?timeout`. |
| `Client.add_account client ~login ~password ~server ()` | Add it without waiting: `{ account; notice; created }`. |
| `Client.account client id` | The same calls for an id you already know, without waiting. |
| `Client.accounts client` | Accounts this key can act on. |
| `Account.get account` / `Account.disconnect account` | One account; remove it. |
| `Account.capabilities account` | What its platform supports. Never connects the account. |
| `Account.summary account` / `Account.info account` | Balance, positions and orders; or just balance. |
| `Account.health account` / `Account.health ~wake:false account` | Connected to the broker and allowed to trade right now; `~wake:false` answers without logging the account in. |

`account` is `Client.account client id` or `Connected.handle connected`.

**Reading**

| Call | What it does |
|---|---|
| `Account.positions account` / `Account.orders account` | Open positions; pending orders. |
| `Account.executions account ?from ?to_ ()` | Fills with commission, swap and fee; the last 24 hours by default. |
| `Account.order_history account ?from ?to_ ()` | Finished orders (filled, cancelled, rejected, expired), newest last. |
| `Account.quote account symbol` | Latest bid and ask. |
| `Account.candles account ~timeframe:M1 ~count:100 symbol` | The latest N candles; `?from` and `?to_` for a range. Up to 5,000. |
| `Account.instruments account` | Contract size, tick size and value, volume limits, swaps, and whether each symbol is tradable. |
| `Account.margin_for account ~symbol ~side ~volume ()` | Margin an order would need. Needs only `read`. |
| `Account.profit_for account ~symbol ~side ~volume ~open_ ~close ()` | Profit between two prices: size a stop from a risk amount. Needs only `read`. |

**Symbols**: `Account.symbols account ?q ?all ()`, `Account.resolve_symbol account name`,
`Account.set_symbol_override account name (Some broker_symbol)` (or `None`),
`Account.set_symbol_map account map`.

**Trading**

| Call | What it does |
|---|---|
| `Account.place_order account ~symbol ~side ~volume ()` | Place an order. `?kind:Limit ~price` or `?kind:Stop ~price` for a pending one. |
| `Account.check_order account ~symbol ~side ~volume ()` | What the broker would say, margin included. Needs only `read`. |
| `Account.cancel_order account ticket` | Cancel a pending order. |
| `Account.modify_order account ~price ~stop_loss_pips ticket` | Move a pending order's price or stops. |
| `Account.modify_position account ~stop_loss_pips ticket` | Move stops (price, `_pips` or `_percent`). |
| `Account.close_position account ?volume ?percent ticket` | Close all or part of a position. |
| `Account.close_positions account ?symbol ?filter ?percent ()` | Bulk close. |
| `Account.close_all` / `close_profitable` / `close_losing account ?symbol ()` | The same, by filter. |

Every trading call also takes `?key`, its idempotency key.

A stop can be a price (`~stop_loss`), a distance in pips (`~stop_loss_pips`) or a percent of
the entry price (`~stop_loss_percent`); the same for take profit. Give each stop one way only.
A close can be by lots or by percent, not both.

```ocaml
Account.place_order account ~symbol:"XAUUSD" ~side:Buy ~volume:0.1 ~stop_loss_pips:20. ~take_profit_percent:1. ()
Account.close_position account ~percent:50. ticket   (* half, rounded down to the lot step *)
```

**TradingView alerts**: `Account.webhook`, `rotate_webhook`, `set_webhook_settings`,
`disable_webhook`, `webhook_deliveries`.

**Groups**: `Client.groups`, `group`, `create_group`, `update_group`, `delete_group`,
`set_group_account`, `remove_group_account`, `set_master`, `rotate_group_webhook`,
`group_deliveries`, `copies`, `copy_events`.

**Team**: `Client.Team.get client`, `.mine`, `.invite client ?role email`, `.revoke_invite`,
`.accept`, `.set_role client ~user_id role`, `.remove`, `.invoices`.
`Client.Keys` needs a signed-in session: a key cannot manage keys.

The full reference, with every type and field, is generated from the source:
`dune build @doc`.

## Advanced

The pieces `connect` is made of stay available: `Client.account client id` for an id you
already have (nothing waits, nothing streams), and `Stream` for a socket of your own.

```ocaml
let stream = ok_exn (Stream.open_ ~sw ~env ~token ()) in
let ticks = ok_exn (Stream.watch stream ~account_id ~symbol:"XAUUSD" Ticks) in
let rec loop () =
  match Stream.next ticks with
  | Some batch ->
      List.iter (fun item -> let q = Types.quote_of_yojson item in Printf.printf "%f %f\n%!" q.bid q.ask) batch;
      loop ()
  | None -> ()
in
loop ()
```

It reconnects and resubscribes like the client's socket (same `Stream.options`), and a
subscription hands over batches of raw items, so it does not de-duplicate fills or track
state. Per-order `magic` and `comment` are on `place_order`, and on every position, order,
fill and finished order.

## Examples

`dune exec examples/first_order.exe`, `close_the_losers.exe`, `watch_gold.exe`,
`every_symbol.exe`.

## Tests

`dune test` runs the unit tests against a stand-in server in `test/standin.ml`: retries and
keys, connect, the socket, feeds, reconnects.


## Install

```sh
opam pin add orderfill https://github.com/orderfill/orderfill-ocaml.git
```

## Help

Docs: <https://docs.orderfill.trade>. Questions and problems: <support@orderfill.trade>.

## Licence

[PolyForm Shield 1.0.0](LICENSE). Use it in your own bots and products, including paid ones.
You may not use it to build or run something that competes with OrderFill.
