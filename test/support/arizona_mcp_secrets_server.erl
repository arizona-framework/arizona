-module(arizona_mcp_secrets_server).
-moduledoc false.

%% A server whose state holds what a client sent, with callbacks that crash in the ways
%% a mistake does.
-behaviour(arizona_mcp).

-export([init/1]).
-export([tools/1]).
-export([handle_tool/4]).
-export([channels/1]).
-export([terminate/2]).

init(Params) ->
    {ok, #{name => ~"secrets", version => ~"1.0.0"}, #{tools => #{}}, Params}.

tools(_State) ->
    [#{name => ~"nested", description => ~"", input_schema => #{type => ~"object"}}].

%% A tuple is no JSON, and it is nested deeply enough to fill the stacktrace.
handle_tool(~"nested", #{~"to" := To}, _Ctx, State) ->
    {reply, #{content => [], structured_content => #{greeting => #{to => {hello, To}}}}, State}.

channels(#{bad_channels := true} = State) ->
    self() ! {later, ~"queued-secret"},
    _ = put(app_key, State),
    channels(maps:update(bad_channels, bad, State));
channels(#{bad_channels := false}) ->
    [];
channels(State) when not is_map_key(bad_channels, State) -> [].

terminate(_Reason, #{bad_terminate := false}) -> ok.
