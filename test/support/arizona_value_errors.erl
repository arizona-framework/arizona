-module(arizona_value_errors).
-moduledoc """
Every error that Erlang or Elixir raises by itself with a value of the app in it, as a
controller action and as a middleware of a page. None of it may stand in the log: each server
adapter's cleaning is held to this one table by the conformance suite.
""".

-export([kinds/0]).
-export([secrets/0]).
-export([handle/2]).
-export([gate/2]).

-define(FORM, #{~"email" => ~"S3CRET@example.org", ~"password" => ~"S3CRETPASSWORD"}).

-spec kinds() -> [{atom(), term()}].
kinds() ->
    [
        {badmatch, {badmatch, ?FORM}},
        {badmatch_tagged, {badmatch, {error, ~"S3CRETVALUE", ?FORM}}},
        {badmatch_text, {badmatch, "S3CRETVALUE"}},
        {badmatch_number, {badmatch, 5511987654321}},
        {badmatch_names, {badmatch, #{~"S3CRET@example.org" => 1, {phone, 5511987654321} => 2}}},
        {badmatch_id, {badmatch, #{id => ~"S3CRETVALUE"}}},
        {case_clause, {case_clause, ?FORM}},
        {try_clause, {try_clause, ?FORM}},
        {else_clause, {else_clause, ?FORM}},
        {with_clause, {with_clause, ?FORM}},
        {badmap, {badmap, ~"S3CRETVALUE"}},
        {badfun, {badfun, ?FORM}},
        {badarity, {badarity, {fun erlang:node/0, [?FORM]}}},
        {badrecord, {badrecord, ?FORM}},
        {badstruct, {badstruct, 'Elixir.User', ?FORM}},
        {badbool, {badbool, 'and', ?FORM}},
        {badarg, {badarg, ?FORM}},
        {badkey, {badkey, ~"S3CRETVALUE9f3b"}},
        {badkey_number, {badkey, 5511987654321}},
        {badkey_map, {badkey, name, ?FORM}},
        {badkey_text, {badkey, name, ~"S3CRETVALUE"}},
        {key_error, #{
            '__struct__' => 'Elixir.KeyError',
            '__exception__' => true,
            key => ~"S3CRETVALUE9f3b",
            term => ?FORM,
            message => nil
        }},
        {exception, {exception, {badmatch, ?FORM}, stack()}},
        {awaited, {{{badmatch, ?FORM}, stack()}, {lists, reverse, [?FORM]}}},
        {bad_generator, {bad_generator, ?FORM}},
        {bad_generators, {bad_generators, {?FORM, []}}},
        {bad_filter, {bad_filter, ?FORM}},
        {nocatch, {nocatch, ?FORM}},
        {unsupported_type, {unsupported_type, {~"S3CRETVALUE", 1}}},
        {called, {{{badmatch, ?FORM}, stack()}, {gen_server, call, [worker, {save, ?FORM}]}}},
        {linked, {{case_clause, ?FORM}, stack()}}
    ].

-spec secrets() -> [binary()].
secrets() ->
    [~"S3CRET", ~"5511987654321"].

-spec handle(arizona_req:request(), term()) -> no_return().
handle(Req, _Ctx) ->
    raise(Req).

-spec gate(arizona_req:request(), arizona_template:bindings()) -> no_return().
gate(Req, _Bindings) ->
    raise(Req).

%% With an app's frame: this module would count as Arizona's own.
raise(Req) ->
    {#{~"kind" := Kind}, _Req} = arizona_req:bindings(Req),
    Reason = proplists:get_value(binary_to_existing_atom(Kind), kinds()),
    erlang:raise(error, Reason, stack()).

stack() ->
    [{my_app_form, save, 1, [{file, "src/my_app_form.erl"}, {line, 12}]}].
