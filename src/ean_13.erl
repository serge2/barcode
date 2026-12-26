-module(ean_13).

% https://en.wikipedia.org/wiki/International_Article_Number#Encoding_of_the_digits

-export([
         encode/1
        ]).

-define(CHARSET, "0123456789").

-define(HALF1_SCHEMA,
        {
         {l,l,l,l,l,l},  % 0
         {l,l,g,l,g,g},  % 1
         {l,l,g,g,l,g},  % 2
         {l,l,g,g,g,l},  % 3
         {l,g,l,l,g,g},  % 4
         {l,g,g,l,l,g},  % 5
         {l,g,g,g,l,l},  % 6
         {l,g,l,g,l,g},  % 7
         {l,g,l,g,g,l},  % 8
         {l,g,g,l,g,l}   % 9
        }).
% L-code and G-code
-define(CODE,
        {
         {2#0001101, 2#0100111},  % 0
         {2#0011001, 2#0110011},  % 1
         {2#0010011, 2#0011011},  % 2
         {2#0111101, 2#0100001},  % 3
         {2#0100011, 2#0011101},  % 4
         {2#0110001, 2#0111001},  % 5
         {2#0101111, 2#0000101},  % 6
         {2#0111011, 2#0010001},  % 7
         {2#0110111, 2#0001001},  % 8
         {2#0001011, 2#0010111}   % 9
        }).
-define(START, <<2#101:3>>).
-define(MIDDLE, <<2#01010:5>>).
-define(STOP, <<2#101:3>>).

% The quiet zone of the symbology, in modules: 11 to the left of the start
% guard and 7 to the right of the stop guard, which with the 95 modules of the
% bars gives the 113 modules of the symbol (GS1 General Specifications,
% tables 5-11 and 5-12).
-define(QUIET_ZONE_LEFT, 11).
-define(QUIET_ZONE_RIGHT, 7).

% The second row marks the guard columns — the modules the decorator draws
% longer than the data bars.  Where the guards sit is fixed for the symbology,
% so the row is a constant: a solid run over each of the three guards (start 3,
% centre 5, stop 3 modules), the data regions of the symbol empty between them.
-define(GUARD_ROW,
        <<0:?QUIET_ZONE_LEFT, 2#111:3, 0:42, 2#11111:5, 0:42, 2#111:3,
          0:?QUIET_ZONE_RIGHT>>).

-spec encode(Text) -> {Width, Height, BarCodeBitmap, Info} | no_return() when
  Text :: binary(), Width::pos_integer(),
  Height :: pos_integer(), BarCodeBitmap :: bitstring(), Info :: map().
encode(Text) ->
    Chars = string:to_graphemes(Text),
    12 == length(Chars) orelse error(incorrect_text),
    lists:all(fun(Ch) -> is_member(Ch, ?CHARSET) end, Chars) orelse error(incorrect_text),
    Values = [value(C, ?CHARSET) || C <- Chars],
    Check = calc_check_sum(Values),
    [FirstValue | RestValues] = Values,
    H1CodesSchema = half1_schema(FirstValue),
    % The check digit closes the row of digits to draw: the first one only
    % picks the parity schema, the rest, check included, become the bars.
    Bitstring = h1_loop(RestValues ++ [Check], H1CodesSchema, ?START, 1),
    Width = bit_size(Bitstring),
    {Width, 2, <<Bitstring/bits, ?GUARD_ROW/bits>>,
     #{text => <<Text/bits, (integer_to_binary(Check))/bits>>}}.

h1_loop([V | Rest], CodesSchema, BinAcc, I) when I =< 6 ->
    CodeType = element(I, CodesSchema),
    Code = translate(V, CodeType),
    h1_loop(Rest, CodesSchema, <<BinAcc/bits, Code:7>>, I + 1);

h1_loop(Vs, _CodesSchema, BinAcc, 7) ->
    h2_loop(Vs, <<BinAcc/bits, ?MIDDLE/bits>>).


h2_loop([V | Rest], BinAcc) ->
    Code = translate(V, r),
    h2_loop(Rest, <<BinAcc/bits, Code:7>>);

h2_loop([], BinAcc) ->
    add_quiet_zone(<<BinAcc/bits, ?STOP/bits>>, ?QUIET_ZONE_LEFT, ?QUIET_ZONE_RIGHT).


-spec calc_check_sum(Values :: list(non_neg_integer())) -> CheckSum :: non_neg_integer().
calc_check_sum(Values) ->
    % The weights alternate 1 and 3 so that the last data digit gets a weight
    % of 3; with twelve data digits the first one therefore gets a weight of 1.
    {_, Sum} = lists:foldl(fun(Value, {Odd, Sum}) ->
                                  {not Odd, Sum + if Odd -> Value * 3; true -> Value end}
                           end, {false, 0}, Values),
    (10 - Sum rem 10) rem 10.


-spec value(Char :: integer(), CharSet :: list(integer())) -> Value :: non_neg_integer().
value(Char, CharSet) ->
    value(Char, CharSet, 0).

value(Char, [Ch | Rest], Pos) ->
    if Char == Ch -> Pos;
       true -> value(Char, Rest, Pos + 1)
    end.


half1_schema(Value) ->
    element(Value + 1, ?HALF1_SCHEMA).

-spec translate(Value :: non_neg_integer(), CodeType :: l | g | r) -> BitCode :: non_neg_integer().
translate(Value, l) ->
    element(1, element(Value + 1, ?CODE));

translate(Value, r) ->
    127 - translate(Value, l); % Inverted value

translate(Value, g) ->
    element(2, element(Value + 1, ?CODE)).

-spec is_member(Char :: integer(), CharSet :: list(integer())) -> boolean().
is_member(Char, CharSet) ->
    lists:member(Char, CharSet).

-spec add_quiet_zone(bitstring(), non_neg_integer(), non_neg_integer()) -> bitstring().
add_quiet_zone(BarCodeData, Left, Right) ->
    <<0:Left, BarCodeData/bits, 0:Right>>.

