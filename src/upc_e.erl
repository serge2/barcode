-module(upc_e).

%% UPC-E, the short member of the EAN/UPC family.  It carries a GTIN-12 whose
%% first digit is zero and whose data hold a run of four or five zeros at the
%% places the standard names; those zeros are dropped, and the six digits that
%% are left stand in the symbol (4.2.3.4.1).  The digit that was dropped and
%% the check digit are not written at all: they are carried by the choice of
%% the number sets A and B for the six digits, in the table 4 the standard
%% gives for the check digit.  A caller hands the whole number to `encode/1'
%% and gets back the compressed symbol; a number that cannot be compressed is
%% refused rather than silently written in full.

-export([
         encode/1
        ]).

-define(CHARSET, "0123456789").

%% The number sets of the symbology: A is the odd set, B the even one, and
%% every code word of B is the mirror of its code word in A (table 1).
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

%% The even set B: the code words of A, complemented and read from the other
%% end (table 1).  It is not the plain complement — that is set C, which a
%% UPC-E symbol never uses.
-define(CODE_B,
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

-define(START, <<2#101:3>>).

%% The special guard that closes a UPC-E symbol: six modules, and the last
%% digit of the symbol runs into it without a space of its own (table 2).
-define(STOP, <<2#010101:6>>).

%% The number sets of the six positions, by the check digit of the number the
%% symbol carries in implicit form (table 4).  $A is the odd set, $B the even.
-define(SETS, list_to_binary(["BBBAAA",   % 0
                              "BBABAA",   % 1
                              "BBAABA",   % 2
                              "BBAAAB",   % 3
                              "BABBAA",   % 4
                              "BAABBA",   % 5
                              "BAAABB",   % 6
                              "BABABA",   % 7
                              "BABAAB",   % 8
                              "BAABAB"])). % 9

%% The quiet zone of the symbology, in modules on each hand of the bars: nine,
%% which with the 51 modules of the bars gives the 69 modules of the symbol
%% (4.3.4).
-define(QUIET_ZONE_SIZE, 9).

%% The second row marks the guard columns — the modules the decorator draws
%% longer than the data bars.  A UPC-E symbol has no center guard: only the
%% start and the special guard reach below the body (4.2.3.4.1).
-spec guard_row() -> bitstring().
guard_row() ->
    <<0:?QUIET_ZONE_SIZE, 2#111:3, 0:42, 2#111111:6, 0:?QUIET_ZONE_SIZE>>.

-type symbol() :: #{width => pos_integer(),
                    height => pos_integer(),
                    bitmap => bitstring(),
                    info => map()}.

-spec encode(Text) -> symbol() | no_return() when Text :: binary().
encode(Text) ->
    Chars = string:to_graphemes(Text),
    12 == length(Chars) orelse error(incorrect_text),
    lists:all(fun(Ch) -> is_member(Ch, ?CHARSET) end, Chars) orelse error(incorrect_text),
    Values = [value(C, ?CHARSET) || C <- Chars],
    [D1 | _] = Values,
    Check = lists:nth(12, Values),
    0 == D1 orelse error({invalid_number_system, D1}),
    Check == check_digit:compute(lists:sublist(Values, 11)) orelse
        error({invalid_check_digit, Text}),
    {DigitsOfSymbol, Rule} = compress(Values),
    Sets = sets_of(Check),
    Bitstring = loop(DigitsOfSymbol, Sets, ?START),
    Width = bit_size(Bitstring),
    % The human readable text of the symbology: the zero of the number system,
    % the six digits of the symbol and the check digit, the two first and the
    % last standing outside the bars (GS1 5.2.5.3).
    Text0 = <<$0, (list_to_binary([D + $0 || D <- DigitsOfSymbol]))/bits,
              (integer_to_binary(Check))/bits>>,
    #{width => Width, height => 2,
      bitmap => <<Bitstring/bits, (guard_row())/bits>>,
      info => #{text => Text0, number => list_to_binary([D + $0 || D <- Values]),
                rule => Rule}}.

%% ===================================================================
%% The dropping of the zeros: 4.2.3.4.2
%% ===================================================================

%% The six digits of the symbol and the name of the rule that gave them.  The
%% rules are tried in the order of the standard, and a number the rules do not
%% reach cannot be written in this symbology at all.
-spec compress([0..9]) -> {[0..9], atom()}.
compress([_, D2, D3, D4, D5, D6, D7, D8, D9, D10, D11, _]) when
      D11 >= 5, D11 =< 9, D7 =:= 0, D8 =:= 0, D9 =:= 0, D10 =:= 0, D6 =/= 0 ->
    {[D2, D3, D4, D5, D6, D11], rule_a};

compress([_, D2, D3, D4, D5, D6, D7, D8, D9, D10, D11, _]) when
      D6 =:= 0, D7 =:= 0, D8 =:= 0, D9 =:= 0, D10 =:= 0, D5 =/= 0 ->
    {[D2, D3, D4, D5, D11, 4], rule_b};

compress([_, D2, D3, D4, D5, D6, D7, D8, D9, D10, D11, _]) when
      D4 =< 2, D5 =:= 0, D6 =:= 0, D7 =:= 0, D8 =:= 0 ->
    {[D2, D3, D9, D10, D11, D4], rule_c};

compress([_, D2, D3, D4, D5, D6, D7, D8, D9, D10, D11, _]) when
      D4 >= 3, D5 =:= 0, D6 =:= 0, D7 =:= 0, D8 =:= 0, D9 =:= 0 ->
    {[D2, D3, D4, D10, D11, 3], rule_d};

compress(_) ->
    error(not_compressible).

%% The sets of the six positions for a check digit (table 4).
-spec sets_of(0..9) -> [byte()].
sets_of(Check) ->
    [Set || <<Set>> <= binary:part(?SETS, Check * 6, 6)].

%% ===================================================================
%% The bars
%% ===================================================================

loop([D | Rest], [Set | Sets], BinAcc) ->
    loop(Rest, Sets, <<BinAcc/bits, (translate(D, Set)):7>>);

loop([], [], BinAcc) ->
    add_quiet_zone(<<BinAcc/bits, ?STOP/bits>>, ?QUIET_ZONE_SIZE).

%% The code word of a digit in the set named: A is the odd set, B its mirror.
-spec translate(0..9, byte()) -> non_neg_integer().
translate(Value, $A) ->
    element(Value + 1, ?CODE);

translate(Value, $B) ->
    element(Value + 1, ?CODE_B).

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

-spec add_quiet_zone(bitstring(), non_neg_integer()) -> bitstring().
add_quiet_zone(BarCodeData, QuietZoneSize) ->
    <<0:QuietZoneSize, BarCodeData/bits, 0:QuietZoneSize>>.
