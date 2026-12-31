-module(my_users).
-moduledoc """
**TEST FIXTURE.** The user store that `my_auth` in `priv/agents.md` leaves to the app.
""".
-export([check/2]).

-spec check(binary(), binary()) -> {ok, pos_integer()} | error.
check(~"ada", ~"right") -> {ok, 7};
check(_Name, _Password) -> error.
