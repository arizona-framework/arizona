-module(arizona_gone_session_store).
-moduledoc """
A session store whose process is gone, so that each call exits.
""".
-behaviour(arizona_session_store).
-export([get/1, put/3, update/3, delete/1]).

-spec get(binary()) -> no_return().
get(_Id) -> gone().

-spec put(binary(), map(), pos_integer()) -> no_return().
put(_Id, _Session, _MaxAge) -> gone().

-spec update(binary(), map(), pos_integer()) -> no_return().
update(_Id, _Session, _MaxAge) -> gone().

-spec delete(binary()) -> no_return().
delete(_Id) -> gone().

gone() -> gen_server:call(?MODULE, anything).
