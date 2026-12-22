-module(arizona_members).
-moduledoc """
**TEST FIXTURE.** A page behind a login, for `arizona_live:disconnect/2`
(`e2e/parallel/arizona_disconnect.spec.js`): `arizona_members_auth` guards it,
subscribes it to its login and its user, and ends it. The logout form posts to
that module's `logout` action, whose response raises `logged_out` here once the
browser has stored the cookie it carries.
""".
-include("arizona_stateful.hrl").
-export([mount/1]).
-export([render/1]).
-export([handle_event/3]).

-spec mount(az:bindings()) -> az:mount_ret().
mount(#{auth := #{login := Login, user := User}} = Bindings) ->
    {
        #{
            id => ~"members",
            title => maps:get(title, Bindings, ~"Members"),
            login => Login,
            user => User,
            count => 0
        },
        #{}
    }.

-spec render(az:bindings()) -> az:template().
render(Bindings) ->
    ?html(
        {main, [{id, ?get(id)}], [
            {h1, [], [?get(title)]},
            {p, [{id, ~"user"}], [?get(user)]},
            {button, [{id, ~"inc"}, {az_click, arizona_js:push_event(~"inc")}], [~"Add"]},
            {p, [{id, ~"count"}], [?get(count)]},
            {a, [{id, ~"ban"}, {href, ~"/members/ban-on-arrival"}, az_navigate], [~"Go"]},
            {form,
                [
                    {id, ~"logout-form"},
                    {az_submit, arizona_js:fetch(~"/members/logout", #{on_repeat => drop})}
                ],
                [{button, [{type, ~"submit"}], [~"Sign out"]}]}
        ]}
    ).

-spec handle_event(az:event_name(), az:event_payload(), az:bindings()) ->
    az:handle_event_ret().
handle_event(~"inc", _Payload, #{user := User, count := Count} = Bindings) ->
    ok = arizona_members_auth:record_event(User),
    {Bindings#{count => Count + 1}, #{}, []};
handle_event(~"logged_out", _Payload, #{login := Login} = Bindings) ->
    ok = arizona_members_auth:end_login_pages(Login),
    {Bindings, #{}, []}.
