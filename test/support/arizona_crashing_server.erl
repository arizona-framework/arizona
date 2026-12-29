-module(arizona_crashing_server).
-moduledoc """
**TEST FIXTURE.** An `arizona_server` whose start fails on an option, in a call that
takes all of them: the stack trace then holds them as its arguments.
""".
-behaviour(arizona_server).

-export([start/2]).
-export([stop/1]).
-export([drain/2]).
-export([notify_drain/2]).
-export([recompile_routes/0]).

-spec start(atom(), map()) -> no_return().
start(_Name, Opts) ->
    maps:get(no_such_option, Opts).

-spec stop(atom()) -> {error, not_found}.
stop(_Name) -> {error, not_found}.

-spec drain(atom(), non_neg_integer()) -> {error, not_found}.
drain(_Name, _Timeout) -> {error, not_found}.

-spec notify_drain(atom(), non_neg_integer()) -> {error, not_found}.
notify_drain(_Name, _Timeout) -> {error, not_found}.

-spec recompile_routes() -> ok.
recompile_routes() -> ok.
