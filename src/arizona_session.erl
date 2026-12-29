-module(arizona_session).
-moduledoc """
Encrypted, durable session cookie codec.

A session is a small map of state carried across requests in a dedicated cookie.
The cookie is encrypted (AES-256-GCM, via `arizona_crypto`) with the `arizona`
`secret_key` application env and stamped with an absolute expiry, so a client can
neither read, forge, nor outlive it. Unlike `arizona_flash`, a session is
**durable**: a plain read does not consume or re-emit it. The cookie is rewritten
only when the app writes the session (`arizona_req:put_session/3`,
`delete_session/2`) and cleared only on `arizona_req:clear_session/1` (logout).

This module owns the wire format: encode/decode the payload and build the
`Set-Cookie` tuples. `arizona_req` integrates it into the request/response stash
(`put_session/3`, `session/1`, `read_session/1`, ...), and the
`arizona_middleware:fetch_session/2` step reads it into the `session` binding.

The cookie is encrypted, so its contents are hidden from the client -- but it still
lives on the client and a cookie store cannot be revoked before its expiry. Keep
sessions small (an id plus light state, well under the ~4KB cookie limit); a
server-side store is the place for large, long-lived, or instantly-revocable state.

## Configuration (`arizona` app env)

- `secret_key` -- required (see `arizona_crypto`); the encryption key.
- `session_max_age` -- cookie lifetime in seconds (default 7 days).
- `session_secure` -- `Secure` cookie flag (default `false`). **Set this to `true` in
  production** so the session cookie is only sent over HTTPS. It defaults to `false`
  because a `Secure` cookie is *silently dropped* over plain HTTP -- breaking local dev
  with no error -- and a deployment behind a TLS-terminating proxy can't be auto-detected.
  Treat enabling it as a deploy-checklist item (mirroring `flash_secure`). Enabling it
  also switches the cookie to the `__Host-az_session` name (see `cookie_name/0`), whose
  browser-enforced `__Host-` prefix closes sibling-subdomain cookie tossing.
- `session_max_bytes` -- max serialized `Set-Cookie` line size, name and attributes
  included (default 4096, what browsers count against their ~4KB cap); `encode/1`
  errors with `{session_too_large, Size, Limit}` past it rather than letting the
  browser drop it.
- `session_store` -- opt into a server-side store (an `arizona_session_store` module, e.g.
  `arizona_session_store_ets`); the cookie then carries only a signed opaque id (`encode_id/1`,
  `decode_id/1`, `set_cookie_id/1`) and the map lives in the store, enabling revocation and
  large state. Unset (the default) keeps the encrypted cookie store. The mode switch is in
  `arizona_req`. The id is signed with the same `session_max_age` expiry the cookie and the
  store entry carry, so expiry never rests on the store alone.
""".

%% --------------------------------------------------------------------
%% API function exports
%% --------------------------------------------------------------------

-export([cookie_name/0]).
-export([encode/1]).
-export([decode/1]).
-export([set_cookie/1]).
-export([clear_cookie/0]).
-export([resp_cookie/2]).
-export([key/1]).
-export([max_age/0]).
-export([new_id/0]).
-export([encode_id/1]).
-export([decode_id/1]).
-export([set_cookie_id/1]).
-export([new_mark/0]).
-export([set_marked_cookie/2]).
-export([decode_marked/1]).
-export([is_reserved/1]).
-export([to_json/2]).
-export([format_error/2]).

%% --------------------------------------------------------------------
%% Ignore xref warnings
%% --------------------------------------------------------------------

%% Public codec, exercised by arizona_req; no other internal callers by design.
-ignore_xref([cookie_name/0]).
-ignore_xref([encode/1]).
-ignore_xref([decode/1]).
-ignore_xref([set_cookie/1]).
-ignore_xref([clear_cookie/0]).
-ignore_xref([resp_cookie/2]).
-ignore_xref([key/1]).
-ignore_xref([max_age/0]).
-ignore_xref([new_id/0]).
-ignore_xref([encode_id/1]).
-ignore_xref([decode_id/1]).
-ignore_xref([set_cookie_id/1]).
-ignore_xref([format_error/2]).

%% Session cookie name and default lifetime (7 days, in seconds). The session is
%% durable across requests, so the lifetime is the real expiry, not a safety net
%% (cf. arizona_flash's 60s). The encrypted payload carries the same TTL, so the
%% server rejects an expired cookie even if the browser replays it.
%% With `session_secure` enabled the name takes the `__Host-` prefix, which a
%% browser only accepts on a Secure, `Path=/`, Domain-less cookie -- see
%% `cookie_name/0`.
-define(COOKIE, ~"az_session").
-define(COOKIE_SECURE, ~"__Host-az_session").
-define(DEFAULT_MAX_AGE, 604800).
%% Crypto domain-separation labels. The cookie-store payload and the store-mode id
%% are distinct token types over the same `secret_key`, so each names its own
%% purpose: neither verifies as the other, nor as another consumer's value
%% (`arizona_flash`).
-define(PURPOSE, ~"arizona.session").
-define(PURPOSE_ID, ~"arizona.session_id").
%% The key beside the app's own in the cookie-store payload that holds the session's mark.
-define(MARK, ~"_az_sid").
%% Browsers cap a single cookie at ~4KB -- counted over at least name + value
%% (Chrome), and RFC 6265's minimum is the whole name + value + attributes line
%% -- and silently drop an oversized `Set-Cookie`, losing the session with no
%% error. Guard the full serialized line (`cookie_overhead/0` + the encoded
%% value) against that so the failure is loud at write time instead: a value
%% that fits the cap alone can still be dropped once the name and attributes
%% are added.
-define(DEFAULT_MAX_BYTES, 4096).

%% --------------------------------------------------------------------
%% API Functions
%% --------------------------------------------------------------------

-doc """
The session cookie name: `az_session`, or `__Host-az_session` when
`session_secure` is enabled.

The `__Host-` prefix makes the browser refuse to store the cookie unless it is
`Secure`, `Path=/`, and Domain-less -- all of which the session cookie already
is when `session_secure` is on. That closes sibling-subdomain cookie tossing: a
compromised `evil.example.com` can plant an `az_session` cookie for
`.example.com` scoped to a more specific `Path`, which browsers order ahead of
the real cookie -- and a planted (validly encrypted, attacker-minted) session
would survive login rotation. A `__Host-` cookie cannot be set with a `Domain`
at all, so no sibling host can shadow it. Read and write sides both resolve the
name here, so they always agree.
""".
-spec cookie_name() -> binary().
cookie_name() ->
    case arizona_config:get_env(session_secure, false) of
        true -> ?COOKIE_SECURE;
        false -> ?COOKIE
    end.

-doc """
Encodes a session map into an encrypted cookie value with a baked-in absolute
expiry (`max_age/0` seconds from now). Errors if `secret_key` is unset, or with
`{session_too_large, Size, Limit}` if the serialized `Set-Cookie` line -- the
cookie name, the encoded value, and the attributes, which is what browsers count
against their ~4KB cap -- exceeds `session_max_bytes` (default 4096): a loud
failure at write time instead of a cookie the browser silently drops.
""".
-spec encode(Session) -> binary() when
    Session :: arizona_req:session().
encode(Session) ->
    Payload = to_json(session, Session),
    Cookie = arizona_crypto:encrypt(?PURPOSE, Payload, #{ttl => max_age()}),
    Limit = max_bytes(),
    case cookie_overhead() + byte_size(Cookie) of
        Size when Size > Limit ->
            erlang:error({session_too_large, Size, Limit}, [Session], [
                {error_info, #{module => ?MODULE}}
            ]);
        _ ->
            Cookie
    end.

-doc """
Decodes and authenticates a cookie value into a session map, returning `#{}` when
the value is tampered, malformed, or its baked-in expiry has passed.
""".
-spec decode(Value) -> arizona_req:session() when
    Value :: binary().
decode(Value) ->
    {Session, _Mark} = decode_marked(Value),
    Session.

%% Internal use only -- the JSON of a session or a flash. The error for a value that has none
%% names its key and why, never the value.
-doc false.
-spec to_json(Kind, Map) -> binary() when
    Kind :: session | flash,
    Map :: #{atom() | binary() => term()}.
to_json(Kind, Map) ->
    case try_json(Map) of
        {ok, Json} -> Json;
        {error, _Why} -> raise_not_storable(Kind, Map)
    end.

-doc "The `Set-Cookie` tuple that carries `Session` to the next request.".
-spec set_cookie(Session) -> {binary(), binary(), arizona_req:resp_cookie_opts()} when
    Session :: arizona_req:session().
set_cookie(Session) ->
    {cookie_name(), encode(Session), cookie_opts(max_age())}.

-doc "The `Set-Cookie` tuple that clears the session (logout).".
-spec clear_cookie() -> {binary(), binary(), arizona_req:resp_cookie_opts()}.
clear_cookie() ->
    {cookie_name(), <<>>, cookie_opts(0)}.

-doc """
The session `Set-Cookie` a response should carry, given the desired next-state
session and whether it was written this request (`Dirty`). Durable semantics: a
clean request (untouched) emits `none` so the client keeps its cookie; a dirty
non-empty session is freshly encrypted and set; a dirty empty session (logout)
clears the cookie.
""".
-spec resp_cookie(SessionOut, Dirty) ->
    {binary(), binary(), arizona_req:resp_cookie_opts()} | none
when
    SessionOut :: arizona_req:session(),
    Dirty :: boolean().
resp_cookie(_SessionOut, false) ->
    none;
resp_cookie(SessionOut, true) when map_size(SessionOut) > 0 ->
    set_cookie(SessionOut);
resp_cookie(_SessionOut, true) ->
    clear_cookie().

-doc "Normalizes a session key (an atom is converted to a binary).".
-spec key(atom() | binary()) -> binary().
key(Key) when is_atom(Key) -> atom_to_binary(Key, utf8);
key(Key) when is_binary(Key) -> Key.

-doc """
The configured session lifetime in seconds (`session_max_age`, default 7 days). The
cookie max-age, the encrypted-payload TTL, and a server-side store entry's TTL are all
this value, so browser and server expiry agree.
""".
-spec max_age() -> non_neg_integer().
max_age() ->
    arizona_config:get_env(session_max_age, ?DEFAULT_MAX_AGE).

%% --- Cookie mode: the mark that tells one session from another ---
%%
%% The cookie changes with every write, so it cannot say whether a session is still the
%% same. The mark can: random, made with the session's first write and kept until it is
%% cleared. It never reaches the app: `arizona_req` keeps it beside the session.

%% Internal use only.
-doc false.
-spec new_mark() -> binary().
new_mark() ->
    base64:encode(crypto:strong_rand_bytes(12), #{mode => urlsafe, padding => false}).

%% Internal use only -- `set_cookie/1` of a session with its mark. One that only fits without
%% goes without: the mark must not be what fails a write.
-doc false.
-spec set_marked_cookie(Session, Mark) ->
    {binary(), binary(), arizona_req:resp_cookie_opts()}
when
    Session :: arizona_req:session(),
    Mark :: binary().
set_marked_cookie(Session, Mark) ->
    try
        set_cookie(Session#{?MARK => Mark})
    catch
        error:{session_too_large, _Size, _Limit} -> set_cookie(Session)
    end.

%% Internal use only -- `decode/1` and the mark, `undefined` in a cookie from before there
%% was one.
-doc false.
-spec decode_marked(Value) -> {arizona_req:session(), binary() | undefined} when
    Value :: binary().
decode_marked(Value) ->
    case decode_payload(Value) of
        #{?MARK := Mark} = Session when is_binary(Mark) -> {maps:remove(?MARK, Session), Mark};
        Session -> {maps:remove(?MARK, Session), undefined}
    end.

%% Internal use only -- whether the framework keeps the key for itself.
-doc false.
-spec is_reserved(binary()) -> boolean().
is_reserved(Key) -> Key =:= ?MARK.

%% --- Store mode: the cookie carries a signed opaque id, the data lives in a store ---

-doc "A fresh opaque session id (128 random bits, lowercase hex).".
-spec new_id() -> binary().
new_id() ->
    binary:encode_hex(crypto:strong_rand_bytes(16), lowercase).

-doc """
Signs a session id into the cookie value (the id is not secret, just unforgeable),
with a `max_age/0` expiry baked into the signature. The store entry carries the
same TTL, so the crypto expiry costs a live session nothing -- it is the backstop
for the case where the store's own expiry does not fire (a custom backend that
ignores its `TtlSecs`, a restored backup, a clock jump), which would otherwise let
a captured cookie resolve to a live session forever.
""".
-spec encode_id(Id) -> binary() when Id :: binary().
encode_id(Id) ->
    arizona_crypto:sign(?PURPOSE_ID, Id, #{ttl => max_age()}).

-doc """
Recovers a session id from a cookie value, returning `error` if tampered,
malformed, expired, or signed under another purpose.
""".
-spec decode_id(Value) -> {ok, binary()} | error when Value :: binary().
decode_id(Value) ->
    arizona_crypto:verify(?PURPOSE_ID, Value).

-doc "The `Set-Cookie` tuple carrying the signed session `Id` (store mode).".
-spec set_cookie_id(Id) -> {binary(), binary(), arizona_req:resp_cookie_opts()} when
    Id :: binary().
set_cookie_id(Id) ->
    {cookie_name(), encode_id(Id), cookie_opts(max_age())}.

%% --------------------------------------------------------------------
%% Format error
%% --------------------------------------------------------------------

-doc """
Formats `arizona_session` runtime errors into a human-readable message. Picked up
by `erl_error:format_exception/3` via the `error_info` annotation at the raise site.
""".
-spec format_error(Reason, Stacktrace) -> ErrorInfo when
    Reason :: term(),
    Stacktrace :: [tuple()],
    ErrorInfo :: #{general := iolist()}.
format_error({session_too_large, Size, Limit}, _ST) ->
    #{
        general =>
            io_lib:format(
                "session Set-Cookie line (name + value + attributes) is ~b bytes, "
                "over the ~b-byte limit; browsers silently drop oversized cookies. "
                "Store less in the session (an id, not a blob), or raise the "
                "`session_max_bytes` application env.",
                [Size, Limit]
            )
    };
format_error({not_storable, Kind, Key, Why}, _ST) ->
    #{
        general => io_lib:format(
            "the ~ts value under ~0tp cannot be stored: ~ts. It is kept as JSON, which holds "
            "UTF-8 binaries, numbers, booleans, atoms, lists and maps.",
            [Kind, Key, not_storable(Why)]
        )
    }.

%% --------------------------------------------------------------------
%% Internal functions
%% --------------------------------------------------------------------

decode_payload(Value) ->
    case arizona_crypto:decrypt(?PURPOSE, Value) of
        {ok, Payload} ->
            %% `decrypt` owns the tamper and cross-purpose checks; the remaining
            %% failure is a decrypted-but-non-JSON payload (this consumer's own
            %% past encoding, or a hand-rolled value encrypted under the session
            %% purpose), which `decode/1`'s total `#{}`-on-anything contract
            %% must still swallow rather than crash on.
            try json:decode(Payload) of
                Session when is_map(Session) -> Session;
                _ -> #{}
            catch
                _:_ -> #{}
            end;
        error ->
            #{}
    end.

not_storable(not_utf8) -> ~"it holds a binary that is not UTF-8";
not_storable(not_json) -> ~"it holds a term JSON has no form for, such as a tuple or a pid".

%% Whose value it is, `json` does not say, and what it raises holds the value itself.
raise_not_storable(Kind, Map) ->
    [{Key, Why} | _] = [
        {Key, Why}
     || Key := Value <- Map, {error, Why} <- [try_json(#{Key => Value})]
    ],
    erlang:error({not_storable, Kind, Key, Why}, none, [{error_info, #{module => ?MODULE}}]).

try_json(Map) ->
    try
        {ok, iolist_to_binary(json:encode(Map))}
    catch
        error:{invalid_byte, _} -> {error, not_utf8};
        error:unexpected_end -> {error, not_utf8};
        error:_ -> {error, not_json}
    end.

%% Maximum serialized `Set-Cookie` line size in bytes (default 4096, the ~4KB
%% browser cap; see `?DEFAULT_MAX_BYTES`).
max_bytes() ->
    arizona_config:get_env(session_max_bytes, ?DEFAULT_MAX_BYTES).

%% What the `Set-Cookie` line adds around the encoded value, mirroring the
%% `arizona_cookie:serialize/3` over this module's own `cookie_opts/1`: `name` + `=`,
%% `; Path=/` (8), `; Max-Age=` (10) plus its digits, `; HttpOnly` (10), and
%% `; SameSite=Lax` (14). The `; Secure` budget (8) and the longer `__Host-`
%% prefixed name are counted regardless of `session_secure`, so enabling it in
%% production never shrinks the budget a session was written against.
cookie_overhead() ->
    MaxAgeDigits = byte_size(integer_to_binary(max_age())),
    byte_size(?COOKIE_SECURE) + 1 + 8 + 10 + MaxAgeDigits + 10 + 14 + 8.

cookie_opts(MaxAge) ->
    #{
        http_only => true,
        same_site => lax,
        path => ~"/",
        max_age => MaxAge,
        secure => arizona_config:get_env(session_secure, false)
    }.
