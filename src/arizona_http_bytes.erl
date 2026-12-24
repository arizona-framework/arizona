-module(arizona_http_bytes).
-moduledoc """
Byte-wise helpers for the HTTP tokens a request carries (header values such as
`Origin`, `X-Forwarded-Proto`, `Accept-Encoding`, `If-None-Match`).

A request header is the client's bytes, UTF-8 or not, so these never look at
characters: `string:trim/1`, `string:lowercase/1` and `string:equal/3` raise
`badarg` on bytes that are not UTF-8, which would turn such a header into a 500.
The tokens compared are ASCII, and the whitespace around them is space or tab
(RFC 9110 OWS), so byte-wise is also what the protocol means.
""".

%% --------------------------------------------------------------------
%% API function exports
%% --------------------------------------------------------------------

-export([lowercase/1]).
-export([trim/1]).

%% --------------------------------------------------------------------
%% API Functions
%% --------------------------------------------------------------------

-doc "`Bin` with its ASCII letters lowercased and every other byte kept.".
-spec lowercase(Bin) -> binary() when
    Bin :: binary().
lowercase(Bin) ->
    <<<<(lower(C))>> || <<C>> <= Bin>>.

-doc "`Bin` without the spaces and tabs around it.".
-spec trim(Bin) -> binary() when
    Bin :: binary().
trim(<<C, Rest/binary>>) when C =:= $\s; C =:= $\t ->
    trim(Rest);
trim(Bin) ->
    trim_end(Bin, byte_size(Bin)).

%% --------------------------------------------------------------------
%% Internal functions
%% --------------------------------------------------------------------

lower(C) when C >= $A, C =< $Z -> C + 32;
lower(C) -> C.

trim_end(Bin, Size) when Size > 0 ->
    case binary:at(Bin, Size - 1) of
        C when C =:= $\s; C =:= $\t -> trim_end(Bin, Size - 1);
        _ -> binary:part(Bin, 0, Size)
    end;
trim_end(_Bin, 0) ->
    <<>>.
