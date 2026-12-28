-module(ean_5).

%% The five-digit add-on symbol that may accompany an EAN-13, UPC-A or UPC-E
%% symbol (GS1 General Specifications 5.2.2.5.2).  Like its two-digit cousin it
%% opens with the add-on guard bar pattern and carries its digits from number
%% sets A and B, divided by the add-on delineator; here the delineator stands
%% between every pair of digits, and there is still no center guard, no stop
%% guard and no check digit of its own.
%%
%% The five digits check themselves through the mix of number sets.  A value V
%% is drawn out of the number — the units digit of three times the sum of the
%% digits in positions one, three and five, plus nine times the sum of the
%% remaining two — and the ten rows of table 5-9 say which set each position
%% takes for that V.  The sets are the two the left half of an EAN-13 symbol
%% uses: set A is the odd parity code, set B its mirror.
%%
%% The symbol answers with one row of modules, not two: nothing in an add-on
%% reaches below the body, the standard extends only the guard bar patterns of
%% the main symbol (5.2.3.2).  Its left quiet zone is the space that separates
%% it from the main symbol, which must not encroach on the right quiet zone of
%% that symbol and must not exceed twelve modules (5.2.3.6); the minimum of
%% seven holds an EAN add-on, a UPC one asks nine.

-export([
         encode/1
        ]).

-define(CHARSET, "0123456789").

% The two number sets an add-on draws on, GS1 table 5-1 — the same two the
% left half of an EAN-13 symbol uses.  Set A is the odd parity code, set B its
% mirror: the bars of a B digit read as the bars of the A digit seen from the
% other side, which leaves B with an even number of dark modules.  B is not the
% complement of A: complementing gives set C, the code of the right half of an
% EAN/UPC symbol, and an add-on never uses it.
-define(SET_A,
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

-define(SET_B,
        {
         2#0100111,
         2#0110011,
         2#0011011,
         2#0100001,
         2#0011101,
         2#0111001,
         2#0000101,
         2#0010001,
         2#0001001,
         2#0010111
        }).

% The number sets of the five positions, one row per value of V, table 5-9.
-define(NUMBER_SETS,
        [
         [b, b, a, a, a],
         [b, a, b, a, a],
         [b, a, a, b, a],
         [b, a, a, a, b],
         [a, b, b, a, a],
         [a, a, b, b, a],
         [a, a, a, b, b],
         [a, b, a, b, a],
         [a, b, a, a, b],
         [a, a, b, a, b]
        ]).

% The auxiliary patterns of the add-on symbol (GS1 table 5-4).
-define(GUARD, <<2#1011:4>>).
-define(DELIMITER, <<2#01:2>>).

% The quiet zones, in modules: seven to separate the add-on from the main
% symbol, five after it, which with the 47 modules of the bars give the 52 the
% standard counts for the symbol (tables 5-11 and 5-12).
-define(QUIET_ZONE_LEFT, 7).
-define(QUIET_ZONE_RIGHT, 5).


-type symbol() :: #{width => pos_integer(),
                    height => pos_integer(),
                    bitmap => bitstring(),
                    info => map()}.

-spec encode(Text) -> symbol() | no_return() when Text :: binary().
encode(Text) ->
    Chars = string:to_graphemes(Text),
    5 == length(Chars) orelse error(incorrect_text),
    lists:all(fun(Ch) -> is_member(Ch, ?CHARSET) end, Chars) orelse error(incorrect_text),
    Values = [value(C, ?CHARSET) || C <- Chars],
    Bars = digits(Values, number_sets(Values)),
    Bitstring = <<0:?QUIET_ZONE_LEFT, Bars/bits, 0:?QUIET_ZONE_RIGHT>>,
    Width = bit_size(Bitstring),
    #{width => Width, height => 1, bitmap => Bitstring,
      info => #{text => Text}}.


% The bars of the add-on: the guard pattern, then a digit, each of them from
% the number set the standard assigns it, divided by the delineator.
-spec digits([non_neg_integer()], [a | b]) -> bitstring().
digits([Value | Rest], [Set | Sets]) ->
    <<?GUARD/bits, (code(Value, Set)):7, (between(Rest, Sets))/bits>>.

-spec between([non_neg_integer()], [a | b]) -> bitstring().
between([], []) ->
    <<>>;

between([Value | Rest], [Set | Sets]) ->
    <<?DELIMITER/bits, (code(Value, Set)):7, (between(Rest, Sets))/bits>>.


% The value V of the five digits, by the procedure of 5.2.2.5.2, and the row
% of table 5-9 it names.
-spec number_sets([non_neg_integer(), ...]) -> [a | b].
number_sets([D1, D2, D3, D4, D5]) ->
    V = (3 * (D1 + D3 + D5) + 9 * (D2 + D4)) rem 10,
    lists:nth(V + 1, ?NUMBER_SETS).


-spec code(Value :: non_neg_integer(), Set :: a | b) -> BitCode :: non_neg_integer().
code(Value, a) ->
    element(Value + 1, ?SET_A);

code(Value, b) ->
    element(Value + 1, ?SET_B).


-spec value(Char :: integer(), CharSet :: list(integer())) -> Value :: non_neg_integer().
value(Char, CharSet) ->
    value(Char, CharSet, 0).

value(Char, [Ch | Rest], Pos) ->
    if Char == Ch -> Pos;
       true -> value(Char, Rest, Pos + 1)
    end.


-spec is_member(Char :: integer(), CharSet :: list(integer())) -> boolean().
is_member(Char, CharSet) ->
    lists:member(Char, CharSet).
