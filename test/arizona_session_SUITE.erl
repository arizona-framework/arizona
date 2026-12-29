-module(arizona_session_SUITE).
-include_lib("stdlib/include/assert.hrl").

-export([all/0]).
-export([init_per_suite/1]).
-export([end_per_suite/1]).

-export([cookie_name_is_az_session/1]).
-export([encode_decode_round_trips/1]).
-export([decode_rejects_tampered/1]).
-export([decode_rejects_malformed/1]).
-export([decode_swallows_decrypted_non_json/1]).
-export([key_normalizes_atom/1]).
-export([resp_cookie_sets_when_dirty_and_present/1]).
-export([resp_cookie_clears_when_dirty_and_empty/1]).
-export([resp_cookie_none_when_clean/1]).
-export([cookie_secure_follows_env/1]).
-export([host_prefix_round_trips_when_secure/1]).
-export([encode_names_the_key_it_cannot_store/1]).
-export([encode_errors_when_too_large/1]).
-export([encode_size_guard_counts_cookie_line/1]).
-export([format_error_renders_too_large_message/1]).
-export([decode_id_rejects_other_consumers_cookie/1]).
-export([decode_id_rejects_expired_id/1]).

%% The session cookie's crypto domain-separation label, mirrored from
%% arizona_session: the wire contract a hand-built value must match to be
%% accepted at all.
-define(PURPOSE, ~"arizona.session").

%% Sequential (not parallel): the cases share the `secret_key` application env.
all() ->
    [
        cookie_name_is_az_session,
        encode_decode_round_trips,
        decode_rejects_tampered,
        decode_rejects_malformed,
        decode_swallows_decrypted_non_json,
        key_normalizes_atom,
        resp_cookie_sets_when_dirty_and_present,
        resp_cookie_clears_when_dirty_and_empty,
        resp_cookie_none_when_clean,
        cookie_secure_follows_env,
        host_prefix_round_trips_when_secure,
        encode_errors_when_too_large,
        encode_names_the_key_it_cannot_store,
        encode_size_guard_counts_cookie_line,
        format_error_renders_too_large_message,
        decode_id_rejects_other_consumers_cookie,
        decode_id_rejects_expired_id
    ].

init_per_suite(Config) ->
    application:set_env(arizona, secret_key, ~"test-secret-key-0123456789abcdef"),
    Config.

end_per_suite(_Config) ->
    application:unset_env(arizona, secret_key),
    ok.

cookie_name_is_az_session(Config) when is_list(Config) ->
    ?assertEqual(~"az_session", arizona_session:cookie_name()).

encode_decode_round_trips(Config) when is_list(Config) ->
    Session = #{~"user_id" => ~"42", ~"theme" => ~"dark"},
    ?assertEqual(Session, arizona_session:decode(arizona_session:encode(Session))).

decode_rejects_tampered(Config) when is_list(Config) ->
    Encoded = arizona_session:encode(#{~"user_id" => ~"42"}),
    %% Corrupt the trailing byte; the AES-GCM tag must fail closed.
    ?assertEqual(#{}, arizona_session:decode(<<Encoded/binary, "x">>)).

decode_rejects_malformed(Config) when is_list(Config) ->
    ?assertEqual(#{}, arizona_session:decode(~"not-a-session")),
    ?assertEqual(#{}, arizona_session:decode(~"")).

decode_swallows_decrypted_non_json(Config) when is_list(Config) ->
    Ttl = arizona_session:max_age(),
    %% A payload that decrypts cleanly (encrypted under the same secret and the
    %% session's own crypto purpose) but is not JSON -- json:decode raises.
    NonJson = arizona_crypto:encrypt(?PURPOSE, ~"not json {{{", #{ttl => Ttl}),
    ?assertEqual(#{}, arizona_session:decode(NonJson)),
    %% Decrypts to valid JSON that is not a map -- the non-map clause.
    NotMap = arizona_crypto:encrypt(?PURPOSE, iolist_to_binary(json:encode(42)), #{ttl => Ttl}),
    ?assertEqual(#{}, arizona_session:decode(NotMap)).

key_normalizes_atom(Config) when is_list(Config) ->
    ?assertEqual(~"user_id", arizona_session:key(user_id)),
    ?assertEqual(~"user_id", arizona_session:key(~"user_id")).

resp_cookie_sets_when_dirty_and_present(Config) when is_list(Config) ->
    {Name, Value, Opts} = arizona_session:resp_cookie(#{~"user_id" => ~"42"}, true),
    ?assertEqual(~"az_session", Name),
    %% The set cookie carries the encrypted session, decodable back to the map.
    ?assertEqual(#{~"user_id" => ~"42"}, arizona_session:decode(Value)),
    ?assert(maps:get(max_age, Opts) > 0),
    ?assertEqual(true, maps:get(http_only, Opts)).

resp_cookie_clears_when_dirty_and_empty(Config) when is_list(Config) ->
    {Name, Value, Opts} = arizona_session:resp_cookie(#{}, true),
    ?assertEqual(~"az_session", Name),
    ?assertEqual(<<>>, Value),
    ?assertEqual(0, maps:get(max_age, Opts)).

resp_cookie_none_when_clean(Config) when is_list(Config) ->
    %% The durable invariant: a clean (unwritten) request emits nothing, even when
    %% the effective session is non-empty -- a read never re-emits the cookie.
    ?assertEqual(none, arizona_session:resp_cookie(#{~"user_id" => ~"42"}, false)).

cookie_secure_follows_env(Config) when is_list(Config) ->
    %% Defaults to false (dev-safe; a Secure cookie is dropped over plain HTTP), and
    %% honors session_secure when set (apps enable it in production).
    {_, _, Default} = arizona_session:resp_cookie(#{~"k" => ~"v"}, true),
    ?assertEqual(false, maps:get(secure, Default)),
    application:set_env(arizona, session_secure, true),
    try
        {_, _, Secure} = arizona_session:resp_cookie(#{~"k" => ~"v"}, true),
        ?assertEqual(true, maps:get(secure, Secure))
    after
        application:unset_env(arizona, session_secure)
    end.

host_prefix_round_trips_when_secure(Config) when is_list(Config) ->
    %% With session_secure enabled the cookie uses the `__Host-` prefixed name,
    %% which the browser only accepts as Secure + Path=/ + Domain-less -- closing
    %% sibling-subdomain cookie tossing (a planted, path-scoped `az_session`
    %% shadow that would otherwise precede the real cookie and survive login
    %% rotation). Write and read sides must agree on the name.
    application:set_env(arizona, session_secure, true),
    try
        ?assertEqual(~"__Host-az_session", arizona_session:cookie_name()),
        %% All three Set-Cookie builders carry the prefixed name and satisfy the
        %% prefix requirements (Secure, Path=/, no Domain).
        {~"__Host-az_session", _, SetOpts} = arizona_session:set_cookie(#{~"k" => ~"v"}),
        ?assertMatch(#{secure := true, path := ~"/"}, SetOpts),
        ?assertNot(maps:is_key(domain, SetOpts)),
        ?assertMatch({~"__Host-az_session", <<>>, _}, arizona_session:clear_cookie()),
        ?assertMatch({~"__Host-az_session", _, _}, arizona_session:set_cookie_id(~"abc")),
        %% End-to-end through arizona_req: a write emits the prefixed cookie and
        %% a follow-up request carrying it reads the session back.
        Req0 = arizona_req_test_adapter:new(#{cookies => []}),
        Req1 = arizona_req:put_session(Req0, user_id, ~"42"),
        [{~"__Host-az_session", Value, _}] = arizona_req:resp_cookies(Req1),
        Req2 = arizona_req_test_adapter:new(#{cookies => [{~"__Host-az_session", Value}]}),
        {Session, _Req3} = arizona_req:read_session(Req2),
        ?assertEqual(#{~"user_id" => ~"42"}, Session)
    after
        application:unset_env(arizona, session_secure)
    end,
    %% secure=false keeps the plain name.
    ?assertEqual(~"az_session", arizona_session:cookie_name()).

%% Whose value it is and why, and nothing of the value.
encode_names_the_key_it_cannot_store(Config) when is_list(Config) ->
    [
        try Encode(#{~"fine" => ~"é", ~"bad" => Value}) of
            Encoded -> error({encoded, Value, Encoded})
        catch
            error:Reason:Stacktrace ->
                ?assertEqual({not_storable, Kind, ~"bad", Why}, Reason),
                #{general := Text} = arizona_session:format_error(Reason, Stacktrace),
                Told = iolist_to_binary([Text, io_lib:format("~0tp", [Stacktrace])]),
                ?assertMatch({_, _}, binary:match(Told, ~"bad")),
                ?assertEqual(nomatch, binary:match(Told, ~"SECRET"))
        end
     || {Kind, Encode} <- [
            {session, fun arizona_session:encode/1}, {flash, fun arizona_flash:encode/1}
        ],
        {Value, Why} <- [
            {{~"SECRET", 1}, not_json},
            {#{~"deep" => [~"SECRET", self()]}, not_json},
            {<<"SECRET", 255>>, not_utf8},
            {<<"SECRET", 16#C3>>, not_utf8}
        ]
    ].

encode_errors_when_too_large(Config) when is_list(Config) ->
    %% A tiny limit forces the guard; the encoded (encrypted) value exceeds 8 bytes.
    application:set_env(arizona, session_max_bytes, 8),
    try
        ?assertError(
            {session_too_large, _, 8},
            arizona_session:encode(#{~"k" => ~"a value well over eight bytes"})
        )
    after
        application:unset_env(arizona, session_max_bytes)
    end.

encode_size_guard_counts_cookie_line(Config) when is_list(Config) ->
    %% Browsers count at least name+value against the ~4096 cap (RFC 6265's
    %% minimum is the whole name+value+attributes line), so a value that fits
    %% `session_max_bytes` alone can still be silently dropped once
    %% `az_session=` and the attributes are added -- exactly the failure the
    %% guard exists to make loud. The guard must therefore measure the full
    %% Set-Cookie line, and the boundary must sit exactly at the limit.
    Session = #{~"user_id" => ~"42"},
    %% The encoded value length is deterministic for a fixed payload (the IV is
    %% random but fixed-size, and base64 length depends only on payload length).
    Value = arizona_session:encode(Session),
    %% Recover the guarded size from the error tuple under an impossible limit.
    application:set_env(arizona, session_max_bytes, 1),
    Size =
        try
            arizona_session:encode(Session)
        catch
            error:{session_too_large, S, 1} -> S
        end,
    try
        %% The guard counts the line, not the bare value: name + "=" +
        %% `; Path=/` (8) + `; Max-Age=` (10) + its digits + `; HttpOnly` (10) +
        %% `; SameSite=Lax` (14) + the `; Secure` budget (8). The Secure flag and
        %% the longer `__Host-` prefixed name are counted regardless of
        %% session_secure, so enabling it in production never shrinks the budget
        %% a session was written against.
        MaxAgeDigits = byte_size(integer_to_binary(arizona_session:max_age())),
        Overhead = byte_size(~"__Host-az_session") + 1 + 8 + 10 + MaxAgeDigits + 10 + 14 + 8,
        ?assertEqual(byte_size(Value) + Overhead, Size),
        %% Boundary: a limit of exactly the line size passes ...
        application:set_env(arizona, session_max_bytes, Size),
        ?assertEqual(byte_size(Value), byte_size(arizona_session:encode(Session))),
        %% ... and one byte under it errors.
        application:set_env(arizona, session_max_bytes, Size - 1),
        ?assertError({session_too_large, Size, _}, arizona_session:encode(Session)),
        %% The constants must cover what the transport serializer actually
        %% emits -- pin them against roadrunner_cookie:serialize/3 over this
        %% module's own opts at the conservatively budgeted maximum (secure
        %% mode: __Host- name + the Secure flag). A serializer growing an
        %% attribute, or a wrong constant, fails here instead of silently
        %% under-counting the budget.
        Serialized = iolist_to_binary(
            roadrunner_cookie:serialize(~"__Host-az_session", Value, #{
                http_only => true,
                secure => true,
                same_site => lax,
                path => ~"/",
                max_age => arizona_session:max_age()
            })
        ),
        ?assert(byte_size(Serialized) =< Size)
    after
        application:unset_env(arizona, session_max_bytes)
    end.

format_error_renders_too_large_message(Config) when is_list(Config) ->
    #{general := Msg} = arizona_session:format_error({session_too_large, 5000, 4096}, []),
    ?assertNotEqual(nomatch, binary:match(iolist_to_binary(Msg), ~"session")).

decode_id_rejects_other_consumers_cookie(Config) when is_list(Config) ->
    %% Every consumer signs with the same secret_key, so without domain separation
    %% a flash cookie (a signed JSON payload) would verify as a store-mode session
    %% id -- leaving only the store lookup between an attacker-shaped payload and
    %% a session id. The purpose label rejects it at the HMAC.
    FlashCookie = arizona_flash:encode(#{~"error" => ~"boom"}),
    ?assertEqual(error, arizona_session:decode_id(FlashCookie)),
    %% The mirror direction: a session-id cookie is not a flash.
    IdCookie = arizona_session:encode_id(arizona_session:new_id()),
    ?assertEqual(#{}, arizona_flash:decode(IdCookie)).

decode_id_rejects_expired_id(Config) when is_list(Config) ->
    %% Store mode: the id cookie carries a signed expiry, so a captured cookie
    %% replayed past `session_max_age` is refused by crypto. Without it, expiry
    %% would rest entirely on the store -- a backend that ignores its TtlSecs, a
    %% restored backup, or a clock jump would let the id resolve indefinitely.
    %% A zero max-age expires at the issuing second, so one second later it is out.
    application:set_env(arizona, session_max_age, 0),
    try
        Id = arizona_session:new_id(),
        Cookie = arizona_session:encode_id(Id),
        ?assertEqual({ok, Id}, arizona_session:decode_id(Cookie)),
        timer:sleep(1100),
        ?assertEqual(error, arizona_session:decode_id(Cookie))
    after
        application:unset_env(arizona, session_max_age)
    end.
