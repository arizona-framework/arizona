-module(arizona_request_scope).
-moduledoc false.
%% Takes back what a request leaves in its process.
%%
%% A page's `mount/1` runs for the HTTP answer too, and there `self()` is the process of the
%% request, which a server may use for another one (Roadrunner does so over HTTP/1.1). So a
%% subscription and a timer work while the request runs, as a `mount/1` may wait for a message,
%% and are undone after it.
%%
%% It knows what `arizona_pubsub` and `arizona_live` started. A message sent by
%% `erlang:send_after/3` or a `pg` group joined directly is not seen.

%% --------------------------------------------------------------------
%% API function exports
%% --------------------------------------------------------------------

-export([page/1]).
-export([action/1]).
-export([upgrade/1]).
-export([subscribed/1]).

%% --------------------------------------------------------------------
%% Macros
%% --------------------------------------------------------------------

%% The channels that the calling process joined since the request began.
-define(KEY, '$arizona_request_channels').

%% --------------------------------------------------------------------
%% API Functions
%% --------------------------------------------------------------------

-spec page(fun(() -> Result)) -> Result.
page(Fun) ->
    scoped(fun() ->
        try
            Fun()
        after
            arizona_live:cancel_pending_timers()
        end
    end).

%% A loop goes on in this process and lives on its subscriptions, so it keeps them. The server
%% must not serve another request there after it. A streamed reply keeps them until its fun has
%% returned.
-spec action(fun(() -> {Reply, Request})) -> {Reply, Request} when
    Reply :: arizona_controller:reply(),
    Request :: arizona_req:request().
action(Fun) ->
    undefined = put(?KEY, []),
    try Fun() of
        {{loop, _Status, _Headers, _State}, _Request} = Looping ->
            _Channels = erase(?KEY),
            Looping;
        {{stream, Status, Headers, Stream}, Request} ->
            Channels = erase(?KEY),
            Scoped = fun(Send) ->
                undefined = put(?KEY, Channels),
                try
                    Stream(Send)
                after
                    leave()
                end
            end,
            {{stream, Status, Headers, Scoped}, Request};
        Replied ->
            ok = leave(),
            Replied
    catch
        Class:Reason:Stacktrace ->
            ok = leave(),
            erlang:raise(Class, Reason, Stacktrace)
    end.

%% The page's middlewares ran in this process. An upgrade makes it the WebSocket's, which drops
%% what is not its own; a refused one may be followed by another request.
-spec upgrade(fun(() -> Upgrade)) -> Upgrade when Upgrade :: arizona_ws:upgrade().
upgrade(Fun) ->
    scoped(fun() ->
        case Fun() of
            {upgrade, _Headers, _State} = Upgrade ->
                _ = put(?KEY, []),
                Upgrade;
            Refused ->
                Refused
        end
    end).

%% Called by `arizona_pubsub` when the calling process joined `Channel`.
-spec subscribed(arizona_pubsub:channel()) -> ok.
subscribed(Channel) ->
    case get(?KEY) of
        undefined ->
            ok;
        Channels ->
            _ = put(?KEY, [Channel | Channels]),
            ok
    end.

%% --------------------------------------------------------------------
%% Internal functions
%% --------------------------------------------------------------------

scoped(Fun) ->
    undefined = put(?KEY, []),
    try
        Fun()
    after
        leave()
    end.

leave() ->
    lists:foreach(
        %% The app may have left it already.
        fun(Channel) -> arizona_pubsub:unsubscribe(Channel, self()) end,
        erase(?KEY)
    ).
