-module(arizona_live_secrets).
-moduledoc false.

%% A view holding a session value, with callbacks that crash in the ways a mistake does.

-include("arizona_stateful.hrl").
-export([mount/1, render/1, handle_event/3, handle_info/2, unmount/1]).
%% The wrong shapes returned here are the point.
-dialyzer({nowarn_function, [handle_info/2]}).

-spec mount(az:bindings()) -> az:mount_ret().
mount(#{bad_mount := true}) ->
    #{id => ~"counter", token => ~"session-secret"};
mount(_Bindings) ->
    _ = put(app_key, ~"dictionary-secret"),
    {
        #{id => ~"counter", session => #{token => ~"session-secret"}, token => ~"session-secret"},
        #{}
    }.

-spec render(az:bindings()) -> az:template().
render(Bindings) ->
    ?html({'div', [{id, ?get(id)}], [?get(token)]}).

-spec handle_event(az:event_name(), az:event_payload(), az:bindings()) -> az:handle_event_ret().
handle_event(~"wrong_shape", _Payload, Bindings) ->
    {Bindings, #{}};
handle_event(~"bad_value", _Payload, Bindings) ->
    {Bindings#{token => {bad, ~"session-secret"}}, #{}, []};
handle_event(~"call_fails", #{~"password" := Password}, Bindings) ->
    ok = gen_server:call(arizona_no_such_server, {login, Password}),
    {Bindings, #{}, []};
%% Three ways to fail on what a client sent, and one of a process linked to this one.
handle_event(~"match", Payload, Bindings) ->
    #{~"name" := _} = Payload,
    {Bindings, #{}, []};
handle_event(~"binary", #{~"a" := Name}, Bindings) ->
    {Bindings#{token => <<"Hi ", Name/binary>>}, #{}, []};
handle_event(~"throw", Payload, _Bindings) ->
    throw(Payload);
handle_event(~"throw_stop", Payload, _Bindings) ->
    throw({stop, Payload});
handle_event(~"throw_reason", Payload, Bindings) ->
    throw({stop, Payload, Bindings});
handle_event(~"throw_state", Payload, _Bindings) ->
    throw({stop, oops, Payload});
handle_event(~"throw_action", Payload, _Bindings) ->
    throw({noreply, Payload, -1});
handle_event(~"linked", Payload, Bindings) ->
    _ = spawn_link(fun() -> exit({failed, Payload}) end),
    {Bindings, #{}, []};
handle_event(~"arm_unmount", _Payload, Bindings) ->
    {Bindings#{bad_unmount => true}, #{}, []};
handle_event(~"known", _Payload, Bindings) ->
    {Bindings, #{}, []}.

-spec handle_info(term(), az:bindings()) -> az:handle_info_ret().
handle_info({wrong_shape, _Secret}, Bindings) ->
    {Bindings, #{}}.

-spec unmount(az:bindings()) -> term().
unmount(#{bad_unmount := false}) -> ok;
unmount(Bindings) when not is_map_key(bad_unmount, Bindings) -> ok.
