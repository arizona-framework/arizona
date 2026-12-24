-module(arizona_ascii).
-moduledoc """
ASCII operations on binaries that need not be UTF-8: a request header the client
sent, a tag or attribute name.

They work byte by byte and never decode characters, so they never raise on bytes
that are not UTF-8, where `string:lowercase/1` and `string:trim/1` would (turning a
client's header into a 500). Only ASCII letters change case, and only spaces and
tabs are trimmed (RFC 9110 OWS), which is what the protocols these serve mean.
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
