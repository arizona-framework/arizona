-module(arizona_members_auth_SUITE).
-moduledoc """
The recipe of "Ending live pages" in `docs/architecture.md`, as
`arizona_members_auth` writes it: no order of a ban against a page mounting leaves
the page open. The ban runs from a hook of the mount itself, so every order is
forced, not raced.
""".
-include_lib("stdlib/include/assert.hrl").
-include_lib("common_test/include/ct.hrl").
-include("arizona_effect.hrl").

-export([all/0]).
-export([init_per_suite/1]).
-export([end_per_suite/1]).
-export([init_per_testcase/2]).
-export([ban_before_the_middleware_halts_it/1]).
-export([ban_between_the_middleware_and_the_join_refuses_the_mount/1]).
-export([ban_after_the_join_ends_the_page/1]).
-export([logout_after_the_join_ends_the_page/1]).
-export([a_page_of_another_user_stays_open/1]).
-export([navigate_into_a_ban_is_answered_with_a_load/1]).
-export([login_drops_the_session_before_it/1]).

all() ->
    [
        ban_before_the_middleware_halts_it,
        ban_between_the_middleware_and_the_join_refuses_the_mount,
        ban_after_the_join_ends_the_page,
        logout_after_the_join_ends_the_page,
        a_page_of_another_user_stays_open,
        navigate_into_a_ban_is_answered_with_a_load,
        login_drops_the_session_before_it
    ].

init_per_suite(Config) ->
    {ok, Started} = application:ensure_all_started(arizona),
    ok = application:set_env(arizona, secret_key, ~"members-suite-secret-key-32bytes"),
    [{started, Started} | Config].

end_per_suite(Config) ->
    ok = application:unset_env(arizona, secret_key),
    [ok = application:stop(App) || App <- lists:reverse(?config(started, Config))],
    ok.

%% The table belongs to the process that runs the test case, as this one is.
init_per_testcase(Case, Config) when is_atom(Case) ->
    ok = arizona_members_auth:init(),
    Config.

%% --------------------------------------------------------------------
%% Test cases
%% --------------------------------------------------------------------

ban_before_the_middleware_halts_it(Config) when is_list(Config) ->
    Login = arizona_members_auth:new_login(~"ann"),
    ok = arizona_members_auth:ban_user(~"ann"),
    ?assertMatch({halt, _}, authenticate(Login)).

ban_between_the_middleware_and_the_join_refuses_the_mount(Config) when is_list(Config) ->
    %% The ban finds no page to end: this one has not joined. Only the check after
    %% the join refuses it.
    [
        begin
            Ban = fun(B) ->
                ?assertEqual([], arizona_pubsub:subscribers({user_pages, ~"ann"})),
                ok = arizona_members_auth:ban_user(~"ann"),
                B
            end,
            ?assertEqual({[], 4501}, open_page(Mode, ~"ann", [Ban], []))
        end
     || Mode <- [connect, resync, deferred_resync]
    ].

ban_after_the_join_ends_the_page(Config) when is_list(Config) ->
    %% The page is on the list by then: its disconnect waits for the mount to end.
    Ban = fun(B) ->
        ok = arizona_members_auth:ban_user(~"ann"),
        B
    end,
    Bye = {effects, [[?EFFECT_NAVIGATE, ~"/login?reason=banned", #{~"full" => true}]]},
    [
        ?assertEqual({Frames, 1000}, open_page(Mode, ~"ann", [], [Ban]))
     || {Mode, Frames} <:- [
            {connect, [Bye]}, {resync, [page, Bye]}, {deferred_resync, [page, Bye]}
        ]
    ].

logout_after_the_join_ends_the_page(Config) when is_list(Config) ->
    End = fun(#{auth := #{login := Login}} = B) ->
        ok = arizona_members_auth:end_login_pages(Login),
        B
    end,
    ?assertEqual(
        {[{effects, [[?EFFECT_NAVIGATE, ~"/login", #{~"full" => true}]]}], 1000},
        open_page(connect, ~"ann", [], [End])
    ).

a_page_of_another_user_stays_open(Config) when is_list(Config) ->
    {reply, _, Socket} = connect(connect, ~"bob", [], []),
    ok = arizona_members_auth:ban_user(~"ann"),
    Pid = arizona_socket:live_pid(Socket),
    %% Answered: nothing in its mailbox ended it.
    ?assertMatch(#{handler := arizona_members}, arizona_live:view_state(Pid)),
    ?assertEqual([Pid], arizona_pubsub:subscribers({user_pages, ~"bob"})),
    ok = arizona_live:stop(Pid).

navigate_into_a_ban_is_answered_with_a_load(Config) when is_list(Config) ->
    %% The page navigated to refuses its mount, so nothing of it ships: the browser
    %% loads its URL, whose middleware halts.
    Ban = fun(B) ->
        ok = arizona_members_auth:ban_user(~"cy"),
        B
    end,
    {cont, _, Bindings} = authenticate(arizona_members_auth:new_login(~"cy")),
    Req = arizona_req_test_adapter:new(#{
        routes => #{
            ~"/members" =>
                {arizona_members, #{
                    bindings => Bindings, on_mount => [Ban, {arizona_members_auth, join_pages}]
                }}
        }
    }),
    {reply, _, Socket} = arizona_socket:init(arizona_root_counter, #{}, Req, #{}),
    Frame = json:encode([~"navigate", #{path => ~"/members", qs => <<>>}, 1]),
    {reply, Answer, _} = arizona_socket:handle_in(iolist_to_binary(Frame), Socket),
    ?assertEqual(
        #{
            ~"r" => 1,
            ~"e" => [[?EFFECT_NAVIGATE, ~"/members", #{~"full" => true, ~"replace" => true}]]
        },
        decode(Answer)
    ).

login_drops_the_session_before_it(Config) when is_list(Config) ->
    Req0 = arizona_req_test_adapter:new(#{params => [{~"user", ~"ann"}], cookies => []}),
    Req1 = arizona_req:put_session(Req0, ~"planted", true),
    {{204, _, _}, Req2} = arizona_members_auth:login(Req1, #{state => undefined, bindings => #{}}),
    ?assertEqual([~"login"], maps:keys(arizona_req:session(Req2))).

%% --------------------------------------------------------------------
%% Helpers
%% --------------------------------------------------------------------

%% Opens a page of `User` with hooks around the one that joins it, and answers what
%% it was sent until its socket closed, and the close code: `page` for a page's
%% markup, `{effects, _}` for effects.
open_page(Mode, User, Before, After) ->
    case connect(Mode, User, Before, After) of
        {close, Code, _, _} ->
            {[], Code};
        {reply, _, Socket} when Mode =:= deferred_resync ->
            %% The frame that mounts it.
            Fps = iolist_to_binary(json:encode([~"cached_fps", []])),
            until_closed(arizona_socket:handle_in(Fps, Socket));
        {reply, _, _} = Mounted ->
            until_closed(Mounted)
    end.

until_closed({close, Code, _, _}) ->
    {[], Code};
until_closed({reply, Frame, Socket}) ->
    {Frames, Code} = until_closed({ok, Socket}),
    {sent(decode(Frame)) ++ Frames, Code};
until_closed({ok, Socket}) ->
    Pid = arizona_socket:live_pid(Socket),
    receive
        {arizona_push, _, _, _, _, _} = Push ->
            until_closed(arizona_socket:handle_info(Push, Socket));
        {'EXIT', Pid, _} = Exit ->
            until_closed(arizona_socket:handle_info(Exit, Socket))
    after 2000 -> error({page_still_open, Pid})
    end.

sent(#{~"o" := _}) -> [page];
sent(#{~"e" := Effects}) -> [{effects, Effects}];
sent(#{~"a" := _}) -> [].

decode(Frame) ->
    json:decode(iolist_to_binary(Frame)).

connect(Mode, User, Before, After) ->
    {cont, Req, Bindings} = authenticate(arizona_members_auth:new_login(User)),
    Opts =
        case Mode of
            connect -> #{};
            resync -> #{reconnect => true};
            deferred_resync -> #{reconnect => true, fps_follow => true}
        end,
    arizona_socket:init(arizona_members, Bindings, Req, Opts#{
        on_mount => Before ++ [{arizona_members_auth, join_pages}] ++ After
    }).

authenticate(Login) ->
    Req = arizona_req_test_adapter:new(#{routes => #{}}),
    arizona_members_auth:require_login(Req, #{session => #{~"login" => Login}}).
