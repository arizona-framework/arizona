-module(arizona_shared_connection).
-moduledoc """
**TEST FIXTURE.** What one visitor's request subscribes to, and the event stream of the next one on
the same connection. The page has no `?connected` guard, on purpose. The rule for an adapter is
in docs/adapters.md, where it tells of a loop: a connection's process must not serve another
request after one.
""".
-include("arizona_stateful.hrl").

-export([mount/1]).
-export([render/1]).
-export([refuse/2]).
-export([answers/2]).
-export([crashes/2]).
-export([streams/2]).
-export([events/2]).
-export([handle_info/3]).

-spec mount(az:bindings()) -> az:mount_ret().
mount(Bindings) ->
    Id = ~"page",
    ok = ?subscribe({shared, alice}),
    _ = ?send(Id, ~"alice's message"),
    _ = ?send_after(Id, 300, ~"alice's timer"),
    %% One that waits for a message gets it.
    ok = arizona_pubsub:broadcast({shared, alice}, ~"alice's first"),
    Seen =
        receive
            ~"alice's first" -> ~"first seen"
        after 1000 -> ~"nothing"
        end,
    {#{id => Id, seen => Seen, crash => maps:get(crash, Bindings, false)}, #{}}.

-spec render(az:bindings()) -> az:template().
render(Bindings) ->
    ?html(
        {'div', [{id, ?get(id)}], [
            ?get(seen),
            case ?get(crash) of
                true -> error(crash);
                false -> ~""
            end
        ]}
    ).

%% A middleware of the page.
-spec refuse(Req, az:bindings()) -> {halt, Req} when Req :: arizona_req:request().
refuse(Req, _Bindings) ->
    ok = ?subscribe({shared, alice}),
    {halt, arizona_req:redirect(Req, ~"/login")}.

%% Subscribes and answers at once.
-spec answers(Req, term()) -> {arizona_controller:reply(), Req} when Req :: arizona_req:request().
answers(Req, _Ctx) ->
    ok = ?subscribe({shared, alice}),
    {{200, [], ~"at once"}, Req}.

-spec crashes(term(), term()) -> no_return().
crashes(_Req, _Ctx) ->
    ok = ?subscribe({shared, alice}),
    error(no_answer).

%% Its fun may wait for a message, too, and subscribe itself.
-spec streams(Req, term()) -> {arizona_controller:reply(), Req} when Req :: arizona_req:request().
streams(Req, _Ctx) ->
    ok = ?subscribe({shared, alice}),
    Stream = fun(Send) ->
        ok = ?subscribe({shared, alice, too}),
        ok = arizona_pubsub:broadcast({shared, alice}, ~"streamed"),
        receive
            ~"streamed" -> ok
        after 1000 -> error(no_message)
        end,
        _ = Send(~"streamed", fin),
        ok
    end,
    {{stream, 200, [], Stream}, Req}.

-spec events(Req, term()) -> {arizona_controller:reply(), Req} when Req :: arizona_req:request().
events(Req, _Ctx) ->
    ok = ?subscribe({shared, bob, arizona_req:qs(Req)}),
    {{loop, 200, [{~"content-type", ~"text/event-stream"}], events}, Req}.

%% Pushes whatever it gets.
-spec handle_info(term(), fun((iodata()) -> term()), events) -> {ok | stop, events}.
handle_info(~"last", Push, State) ->
    _ = Push(~"last"),
    {stop, State};
handle_info(Message, Push, State) ->
    _ = Push(io_lib:format("~0tp;", [Message])),
    {ok, State}.
