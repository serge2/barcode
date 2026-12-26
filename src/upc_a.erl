-module(upc_a).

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

% The quiet zone of the symbology, in modules: 9 on each hand, which with the
% 95 modules of the bars gives the 113 modules of the symbol (GS1 General
% Specifications, tables 5-11 and 5-12).
-define(QUIET_ZONE_SIZE, 9).

% The second row marks the guard columns — the modules the decorator draws
% longer than the data bars.  The three guards sit at fixed places (start 3,
% centre 5, stop 3 modules), but UPC-A is the one EAN/UPC symbology where the
% row is not a constant: the standard extends the bars of the first and the
% last digit down as well, beside the digits of the human readable text that
% stand under them (GS1 General Specifications 5.2.3.2).  Those two are the
% code words of the first and the last digit, so the row carries them.
-spec guard_row(non_neg_integer(), non_neg_integer()) -> bitstring().
guard_row(First, Last) ->
    <<0:?QUIET_ZONE_SIZE, 2#111:3, First:7, 0:35, 2#11111:5, 0:35, Last:7,
      2#111:3, 0:?QUIET_ZONE_SIZE>>.

-spec encode(Text) -> {Width, Height, BarCodeBitmap, Info} | no_return() when
  Text :: binary(), Width::pos_integer(),
  Height :: pos_integer(), BarCodeBitmap :: bitstring(), Info :: map().
encode(Text) ->
    Chars = string:to_graphemes(Text),
    11 == length(Chars) orelse error(incorrect_text),
    lists:all(fun(Ch) -> is_member(Ch, ?CHARSET) end, Chars) orelse error(incorrect_text),
    Values = [value(C, ?CHARSET) || C <- Chars],
    Check = calc_check_sum(Values),
    % The check digit closes the row of digits to draw: every one of them,
    % check included, becomes the bars.
    Bitstring = h1_loop(Values ++ [Check], ?START, 1),
    Width = bit_size(Bitstring),
    Guards = guard_row(translate(hd(Values), l), translate(Check, r)),
    {Width, 2, <<Bitstring/bits, Guards/bits>>,
     #{text => <<Text/bits, (integer_to_binary(Check))/bits>>}}.

h1_loop([V | Rest], BinAcc, I) when I =< 6 ->
    Code = translate(V, l),
    h1_loop(Rest, <<BinAcc/bits, Code:7>>, I + 1);

h1_loop(Vs, BinAcc, 7) ->
    h2_loop(Vs, <<BinAcc/bits, ?MIDDLE/bits>>).

h2_loop([V | Rest], BinAcc) ->
    Code = translate(V, r),
    h2_loop(Rest, <<BinAcc/bits, Code:7>>);

h2_loop([], BinAcc) ->
    add_quiet_zone(<<BinAcc/bits, ?STOP/bits>>, ?QUIET_ZONE_SIZE).


-spec calc_check_sum(Values :: list(non_neg_integer())) -> CheckSum :: non_neg_integer().
calc_check_sum(Values) ->
    {_, Sum} = lists:foldl(fun(Value, {Odd, Sum}) ->
                                  {not Odd, Sum + if Odd -> Value * 3; true -> Value end}
                           end, {true, 0}, Values),
    (10 - Sum rem 10) rem 10.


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
