-module(ean_8).

-export([
         encode/1
        ]).

-define(CHARSET, "0123456789").
-define(CODE,
        {
         2#0001101,
         2#0011001,
         2#0010011,
         2#0111101,
         2#0100011,
         2#0110001,
         2#0101111,
         2#0111011,
         2#0110111,
         2#0001011
        }).
-define(START, <<2#101:3>>).
-define(MIDDLE, <<2#01010:5>>).
-define(STOP, <<2#101:3>>).

% The quiet zone of the symbology, in modules: 7 on each hand, which with the
% 67 modules of the bars gives the 81 modules of the symbol (GS1 General
% Specifications, tables 5-11 and 5-12).
-define(QUIET_ZONE_SIZE, 7).

% The second row marks the guard columns — the modules the decorator draws
% longer than the data bars.  Where the guards sit is fixed for the symbology,
% so the row is a constant: a solid run over each of the three guards (start 3,
% centre 5, stop 3 modules), the data regions of the symbol empty between them.
-define(GUARD_ROW,
        <<0:?QUIET_ZONE_SIZE, 2#111:3, 0:28, 2#11111:5, 0:28, 2#111:3,
          0:?QUIET_ZONE_SIZE>>).


-type symbol() :: #{width => pos_integer(),
                    height => pos_integer(),
                    bitmap => bitstring(),
                    info => map()}.

-spec encode(Text) -> symbol() | no_return() when Text :: binary().
encode(Text) ->
    Chars = string:to_graphemes(Text),
    7 == length(Chars) orelse error(incorrect_text),
    lists:all(fun(Ch) -> is_member(Ch, ?CHARSET) end, Chars) orelse error(incorrect_text),
    Values = [value(C, ?CHARSET) || C <- Chars],
    Check = check_digit:compute(Values),
    % The check digit closes the row of digits to draw: every one of them,
    % check included, becomes the bars.
    Bitstring = h1_loop(Values ++ [Check], ?START, 1),
    Width = bit_size(Bitstring),
    #{width => Width, height => 2, bitmap => <<Bitstring/bits, ?GUARD_ROW/bits>>,
      info => #{text => <<Text/bits, (integer_to_binary(Check))/bits>>}}.

h1_loop([V | Rest], BinAcc, I) when I =< 4 ->
    Code = translate(V, l),
    h1_loop(Rest, <<BinAcc/bits, Code:7>>, I + 1);

h1_loop(Vs, BinAcc, 5) ->
    h2_loop(Vs, <<BinAcc/bits, ?MIDDLE/bits>>).

h2_loop([V | Rest], BinAcc) ->
    Code = translate(V, r),
    h2_loop(Rest, <<BinAcc/bits, Code:7>>);

h2_loop([], BinAcc) ->
    add_quiet_zone(<<BinAcc/bits, ?STOP/bits>>, ?QUIET_ZONE_SIZE).



-spec value(Char :: integer(), CharSet :: list(integer())) -> Value :: non_neg_integer().
value(Char, CharSet) ->
    value(Char, CharSet, 0).

value(Char, [Ch | Rest], Pos) ->
    if Char == Ch -> Pos;
       true -> value(Char, Rest, Pos + 1)
    end.


-spec translate(Value :: non_neg_integer(), CodeType :: l | r) -> BitCode :: non_neg_integer().
translate(Value, l) ->
    element(Value + 1, ?CODE);

translate(Value, r) ->
    127 - translate(Value, l). % Inverted values

-spec is_member(Char :: integer(), CharSet :: list(integer())) -> boolean().
is_member(Char, CharSet) ->
    lists:member(Char, CharSet).

-spec add_quiet_zone(bitstring(), non_neg_integer()) -> bitstring().
add_quiet_zone(BarCodeData, QuietZoneSize) ->
    <<0:QuietZoneSize, BarCodeData/bits, 0:QuietZoneSize>>.
