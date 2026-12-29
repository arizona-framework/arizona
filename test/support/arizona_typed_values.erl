-module(arizona_typed_values).
-moduledoc """
**TEST FIXTURE.** A form of the signed-in user: a text and a password field the user
types into, and a hidden field the server fills with the user's name. The page shows
what the last submit and the last `az-change` carried, and whose view received it.
Drives `e2e/parallel/arizona_typed_values.spec.js`.
""".
-include("arizona_stateful.hrl").
-export([mount/1, render/1, handle_event/3]).
-export([own_login/2]).

%% Middleware: an app that keeps its logins in a cookie of its own, not in the session.
-spec own_login(arizona_req:request(), az:bindings()) -> arizona_middleware:middleware_result().
own_login(Req0, Bindings) ->
    {Cookies, Req} = arizona_req:cookies(Req0),
    case lists:keyfind(~"own_login", 1, Cookies) of
        {_, User} -> {cont, arizona_req:put_viewer(Req, User), Bindings#{user => User}};
        false -> {halt, arizona_req:redirect(Req, ~"/login")}
    end.

-spec mount(az:bindings()) -> az:mount_ret().
mount(Bindings) ->
    {
        #{
            id => ~"page",
            user => maps:get(user, Bindings),
            saved => ~"",
            changed => ~""
        },
        #{}
    }.

-spec render(az:bindings()) -> az:template().
render(Bindings) ->
    ?html(
        {main, [{id, ?get(id)}], [
            {h1, [{id, ~"user"}], [?get(user)]},
            {form,
                [
                    {id, ~"profile"},
                    {az_change, arizona_js:push_event(~"changed")},
                    {az_submit, arizona_js:push_event(~"save")}
                ],
                [
                    {input, [{type, ~"hidden"}, {name, ~"owner"}, {value, ?get(user)}]},
                    {input, [{type, ~"text"}, {name, ~"note"}]},
                    {input, [{type, ~"password"}, {name, ~"secret"}]},
                    {input, [{type, ~"text"}, {name, ~"tax_id"}, az_private]},
                    {button, [{id, ~"save"}], [~"Save"]}
                ]},
            {p, [{id, ~"saved"}], [?get(saved)]},
            {p, [{id, ~"changed"}], [?get(changed)]}
        ]}
    ).

-spec handle_event(az:event_name(), az:event_payload(), az:bindings()) ->
    az:handle_event_ret().
handle_event(~"save", Payload, Bindings) ->
    {Bindings#{saved => received(Payload, Bindings)}, #{}, []};
handle_event(~"changed", Payload, Bindings) ->
    {Bindings#{changed => received(Payload, Bindings)}, #{}, []}.

received(Payload, #{user := User}) ->
    Fields = maps:with([~"owner", ~"note", ~"secret"], Payload),
    iolist_to_binary(json:encode(#{~"view_of" => User, ~"fields" => Fields})).
