-module(std_2_of_5).

-export([
         encode/1
        ]).

%% Standard 2 of 5, the non interleaved member of the 2 of 5 family.  Only the
%% bars carry information: every character is five bars, two of them wide, and
%% the spaces between them are always narrow.  The symbology is described by
%% widths of elements, narrow one module and wide three modules, so that the
%% start, the data and the stop all speak the same ratio; a symbol that mixes
%% a 2:1 start with 3:1 data cannot be calibrated by a reader.

-define(CHARSET, "0123456789").

%% The five bars of a digit, narrow or wide, followed by a narrow space.
-define(SCHEMA,
        {
         [n,n,w,w,n],             % 0
         [w,n,n,n,w],             % 1
         [n,w,n,n,w],             % 2
         [w,w,n,n,n],             % 3
         [n,n,w,n,w],             % 4
         [w,n,w,n,n],             % 5
         [n,w,w,n,n],             % 6
         [n,n,n,w,w],             % 7
         [w,n,n,w,n],             % 8
         [n,w,n,w,n]              % 9
        }).

%% The start carries three wide-narrow bars, the stop mirrors them; both keep
%% the spaces narrow, as the symbology asks.
-define(START_SCHEMA, [w,w,n]).
-define(STOP_SCHEMA,  [w,n,w]).

%% The quiet zone of the symbology, in modules, on each hand of the bars.
-define(QUIET_ZONE_SIZE, 10).

%% The coder answers with one row of modules and the text it encoded; the
%% height, the colors and the human readable digits are the business of
%% `std_2_of_5_decor'.
-type symbol() :: #{width => pos_integer(),
                    height => pos_integer(),
                    bitmap => bitstring(),
                    info => map()}.

-spec encode(Text) -> symbol() | no_return() when Text :: binary().
encode(Text) when not is_binary(Text) ->
    error(incorrect_text);
encode(Text) ->
    Chars = string:to_graphemes(Text),
    length(Chars) >= 1 orelse error(incorrect_text),
    lists:all(fun(Ch) -> is_member(Ch, ?CHARSET) end, Chars) orelse error(incorrect_text),
    Bitstring = loop(Chars, bars_code(?START_SCHEMA)),
    Width = bit_size(Bitstring),
    #{width => Width, height => 1, bitmap => Bitstring,
      info => #{text => Text}}.

loop([Ch | Rest], BinAcc) ->
    Code = bars_code(translate(value(Ch, ?CHARSET))),
    loop(Rest, <<BinAcc/bits, Code/bits>>);

loop([], BinAcc) ->
    add_quiet_zone(<<BinAcc/bits, (bars_code(?STOP_SCHEMA))/bits>>, ?QUIET_ZONE_SIZE).

%% The bars of a character: every bar is followed by a narrow space, the last
%% one being the gap to the next character.
-spec bars_code([n | w]) -> bitstring().
bars_code(Schema) ->
    lists:foldl(fun(W, Acc) -> <<Acc/bits, (bar(W))/bits, 0:1>> end, <<>>, Schema).

-spec bar(n | w) -> bitstring().
bar(n) -> <<1:1>>;
bar(w) -> <<2#111:3>>.

-spec value(Char :: integer(), CharSet :: list(integer())) -> Value :: non_neg_integer().
value(Char, CharSet) ->
    value(Char, CharSet, 0).

value(Char, [Ch | Rest], Pos) ->
    if Char == Ch -> Pos;
       true -> value(Char, Rest, Pos + 1)
    end.

-spec translate(Value :: non_neg_integer()) -> [n | w].
translate(Value) ->
    element(Value + 1, ?SCHEMA).

-spec is_member(Char :: integer(), CharSet :: list(integer())) -> boolean().
is_member(Char, CharSet) ->
    lists:member(Char, CharSet).

-spec add_quiet_zone(bitstring(), non_neg_integer()) -> bitstring().
add_quiet_zone(BarCodeData, QuietZoneSize) ->
    <<0:QuietZoneSize, BarCodeData/bits, 0:QuietZoneSize>>.
