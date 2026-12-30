-module(micro_qr).

%% The encoder of a Micro QR Code symbol: it answers with the picture of the
%% symbol and the map of what it settled on, and knows nothing about how the
%% picture is later painted — that is the business of `micro_qr_decor'.
%%
%% A Micro QR Code is the small brother of a QR Code symbol (6.3.2.2): one
%% finder pattern instead of three, timing patterns along the top row and the
%% left column instead of across the symbol, and a single copy of the format
%% information.  Four sizes exist, versions M1 to M4, 11 to 17 modules wide,
%% and the quiet zone is two modules rather than four (6.3.8).  The rest —
%% the character sets of the modes, the Reed–Solomon code of the error
%% correction, the zigzag of the codewords — is the QR Code of `qrcode'.
%%
%% The smaller frame costs capacity and freedom.  A version carries only the
%% modes its mode indicator can name: M1 has no indicator at all and is
%% therefore numeric only, M2 adds alphanumeric, M3 and M4 add the byte mode
%% (table 2).  The levels are fixed per version as well: M1 carries no
%% correction words at all, only the detection code, and M4 is the only
%% version which reaches level Q (table 9).  The encoder takes the smallest
%% version able to hold the text and the strongest level that version offers,
%% unless the caller names its own.
%%
%% One mode per symbol: the text is encoded in the narrowest mode covering
%% all of its characters, which is what the optimization of J.3 comes down to
%% for a text that does not mix two character sets.  Switching modes inside a
%% Micro QR symbol is not offered.

-export([
         encode/1,
         encode/2
        ]).

-export_type([symbol/0, version/0, ecc_level/0]).

-type version() :: m1 | m2 | m3 | m4.

%% `none' is the level of version M1: the symbol carries no correction words,
%% only the detection code of its error correction code (table 9).
-type ecc_level() :: none | l | m | q.

-type symbol() :: #{width => pos_integer(),
                    height => pos_integer(),
                    bitmap => bitstring(),
                    info => symbol_info()}.

%% What the coder settled on: the version and the level the text was fitted
%% into, the mask the symbol paints with, the sizes of the symbol with and
%% without its quiet zone, and the number of modules the error correction of
%% that level brings back.
-type symbol_info() :: #{version => version(),
                         ecc_level => ecc_level(),
                         mask => 0..3,
                         size => pos_integer(),
                         modules => pos_integer(),
                         quiet_zone => pos_integer(),
                         recovery => non_neg_integer()}.

-type options() :: #{version => version(),
                     ecc_level => ecc_level() | auto,
                     quiet_zone => pos_integer()}.

%% The width of the free band the symbology gives, 6.3.8.
-define(QUIET_ZONE, 2).

%%% ===================================================================
%%% The versions and their tables
%%% ===================================================================

-define(VERSIONS, [m1, m2, m3, m4]).

%% The modes a version can name, table 2.  M1 has no mode indicator at all.
-define(MODES, #{m1 => [numeric],
                 m2 => [numeric, alphanumeric],
                 m3 => [numeric, alphanumeric, byte],
                 m4 => [numeric, alphanumeric, byte]}).

%% The value of the indicator of a mode, table 2.  How many bits the version
%% gives it is a separate matter: M2 has one, M3 two and M4 three, and M1 has
%% none at all.

%% The width of the character count indicator, per mode and version, table 3.
-define(COUNT_BITS, #{numeric => #{m1 => 3, m2 => 4, m3 => 5, m4 => 6},
                      alphanumeric => #{m2 => 3, m3 => 4, m4 => 5},
                      byte => #{m3 => 4, m4 => 5}}).

%% The terminator, the run of zero bits which closes the stream, table 2.
-define(TERMINATOR_BITS, #{m1 => 3, m2 => 5, m3 => 7, m4 => 9}).

%% The levels a version offers with the number of the symbol the format
%% information carries and the size of the symbol in modules: table 9 and
%% table 13.
-define(LEVELS, #{m1 => [{none, 0, 11}],
                  m2 => [{l, 1, 13}, {m, 2, 13}],
                  m3 => [{l, 3, 15}, {m, 4, 15}],
                  m4 => [{l, 5, 17}, {m, 6, 17}, {q, 7, 17}]}).

%% The error correction of a version and level: the total number of codewords
%% of the symbol and how many of them carry the data, table 9.  Every Micro
%% QR symbol is a single block, so blocks are never interleaved.
-define(ECC, #{{m1, none} => {5, 3},
               {m2, l} => {10, 5},
               {m2, m} => {10, 4},
               {m3, l} => {17, 11},
               {m3, m} => {17, 9},
               {m4, l} => {24, 16},
               {m4, m} => {24, 14},
               {m4, q} => {24, 10}}).

%% The versions whose data carries one codeword in a square block of 2 x 2
%% modules instead of the usual two columns, and the number of that codeword
%% among the data ones (7.7.3, figure 11).  Such a block holds four modules,
%% so four bits of the stream are enough to fill it.
-define(SQUARE_BLOCKS, #{{m1, none} => 3, {m3, l} => 11, {m3, m} => 9}).

%% The mask patterns of the symbology, table 10 and figure 22, numbered 0 to
%% 3 here.  The first one is the parity of the row alone — the pattern of
%% horizontal stripes — not the checkerboard of the QR Code mask 000; the
%% three others are the patterns of a QR Code symbol with the same numbers.
-define(MASKS, [fun (I, _J) -> I rem 2 =:= 0 end,
                fun (I, J) -> ((I div 2) + (J div 3)) rem 2 =:= 0 end,
                fun (I, J) -> ((I * J) rem 2 + (I * J) rem 3) rem 2 =:= 0 end,
                fun (I, J) -> (((I + J) rem 2) + ((I * J) rem 3)) rem 2 =:= 0 end]).

%% The mask of the format information, 7.9.2, and the generator of its BCH
%% code, appendix C.
-define(FORMAT_MASK, 2#100010001000101).
-define(BCH_GENERATOR, 2#10100110111).

%% The codewords the stream is padded with once the terminator has been
%% written, 7.4.10.
-define(PAD_CODEWORDS, [16#EC, 16#11]).

%%% ===================================================================
%%% The entry points
%%% ===================================================================

%% The settings of the coder.  `version' pins the size of the symbol, and a
%% text which does not fit the pinned size is an error rather than a reason
%% to grow the symbol.  `ecc_level' names the level; `auto', the default,
%% takes the strongest one the chosen version offers.  `quiet_zone' is the
%% width of the free band on each hand, which the symbology gives as two
%% modules (6.3.8).
-spec encode(binary()) -> symbol() | no_return().
encode(Text) ->
    encode(Text, #{}).

-spec encode(binary(), options()) -> symbol() | no_return().
encode(Text, _Options) when not is_binary(Text) ->
    error(incorrect_text);
encode(_Text, Options) when not is_map(Options) ->
    error({invalid_options, Options});
encode(Text, Options) ->
    O = parse_options(Options),
    case Text of
        <<>> -> error(incorrect_text);
        _ -> encoded(Text, O)
    end.

encoded(Text, O) ->
    Mode = mode_of(Text),
    {{Version, Level, Number, Modules}, Quiet} =
        {choose(Mode, Text, maps:get(version, O), maps:get(ecc_level, O)),
         maps:get(quiet_zone, O)},
    Codewords = codewords(Mode, Text, Version, Level),
    {Grid, Area} = placed(Codewords, Version, Level, Modules),
    Mask = choose_mask(Grid, Area, Modules),
    Painted = paint_format(apply_mask(Grid, Area, Mask, Modules),
                           Number, Mask, Modules),
    Bitmap = render(Painted, Modules, Quiet),
    #{width => Modules + 2 * Quiet, height => Modules + 2 * Quiet,
      bitmap => Bitmap,
      info => #{version => Version, ecc_level => Level, mask => Mask,
                size => Modules + 2 * Quiet, modules => Modules,
                quiet_zone => Quiet, recovery => recovery(Version, Level)}}.

%%% ===================================================================
%%% The settings
%%% ===================================================================

-spec options() -> map().
options() ->
    #{version => undefined, ecc_level => auto, quiet_zone => ?QUIET_ZONE}.

-spec parse_options(map()) -> map().
parse_options(Options) ->
    maps:fold(fun check_option/3, options(), Options).

-spec check_option(term(), term(), map()) -> map().
check_option(version, undefined, Acc) ->
    Acc#{version => undefined};
check_option(version, Version, Acc) when Version =:= m1; Version =:= m2;
                                         Version =:= m3; Version =:= m4 ->
    Acc#{version => Version};
check_option(ecc_level, auto, Acc) ->
    Acc#{ecc_level => auto};
check_option(ecc_level, Level, Acc) when Level =:= none; Level =:= l;
                                         Level =:= m; Level =:= q ->
    Acc#{ecc_level => Level};
check_option(quiet_zone, Size, Acc) when is_integer(Size), Size >= ?QUIET_ZONE ->
    Acc#{quiet_zone => Size};
check_option(Option, Value, _Acc) ->
    error({invalid_option, Option, Value}).

%%% ===================================================================
%%% The mode, the version and the level
%%% ===================================================================

%% The narrowest mode which covers every character of the text.  The sets of
%% the modes are nested, so the narrowest one is also the cheapest.
-spec mode_of(binary()) -> numeric | alphanumeric | byte.
mode_of(Text) ->
    case {all(Text, fun is_digit/1), all(Text, fun is_alphanumeric/1)} of
        {true, _} -> numeric;
        {false, true} -> alphanumeric;
        {false, false} -> byte
    end.

all(Text, Fun) ->
    lists:all(Fun, binary_to_list(Text)).

is_digit(C) -> C >= $0 andalso C =< $9.

%% The characters of the alphanumeric set, 6.4.4 table 5.
is_alphanumeric(C) ->
    is_digit(C) orelse (C >= $A andalso C =< $Z) orelse
    lists:member(C, " $%*+-./:").

%% The first version big enough for the text and, within it, the level asked
%% for or the strongest one the version has.  The levels of a version are
%% listed strongest last, so `auto' walks them from the bottom.
-spec choose(numeric | alphanumeric | byte, binary(),
             version() | undefined, ecc_level() | auto) ->
        {version(), ecc_level(), 0..7, pos_integer()}.
choose(Mode, Text, Pinned, Asked) ->
    Candidates = [{Version, Level, Number, Modules}
                  || Version <- ?VERSIONS,
                     (Pinned =:= undefined) orelse (Version =:= Pinned),
                     lists:member(Mode, maps:get(Version, ?MODES)),
                     {Level, Number, Modules} <- lists:reverse(maps:get(Version, ?LEVELS)),
                     level_ok(Asked, Level),
                     fits(Mode, Text, Version, Level)],
    case Candidates of
        [] when Pinned =:= undefined ->
            error({too_much_data, m4, Asked});
        [] ->
            error({too_much_data, Pinned, Asked});
        [{Version, Level, Number, Modules} | _] ->
            {Version, Level, Number, Modules}
    end.

level_ok(auto, _Level) ->
    true;
level_ok(Level, Level) ->
    true;
level_ok(_Asked, _Level) ->
    false.

fits(Mode, Text, Version, Level) ->
    bit_length(Mode, Text, Version) =< data_bits(Version, Level).

%% How many bits of the stream the version and level carry.  M1 and M3 give
%% one of their codewords to a square block of four modules rather than to
%% the usual two columns of them, so that word carries four bits and not
%% eight (table 1, note a; 7.7.3).
data_bits(Version, Level) ->
    {_Total, Data} = maps:get({Version, Level}, ?ECC),
    Data * 8 - square_bits(Version, Level).

square_bits(Version, Level) ->
    case square_block(Version, Level) of
        undefined -> 0;
        _ -> 4
    end.

%% The stream the text needs: the indicator of the mode, which M1 does not
%% have, the count of the characters, and the characters themselves.
bit_length(Mode, Text, Version) ->
    Indicator = case Version of
                    m1 -> 0;
                    _ -> indicator_bits(Version)
                end,
    case count_bits(Mode, Version) of
        undefined -> error({invalid_mode_for_version, Mode, Version});
        Count -> Indicator + Count + payload_bits(Mode, byte_size(Text))
    end.

count_bits(Mode, Version) ->
    maps:get(Version, maps:get(Mode, ?COUNT_BITS), undefined).

payload_bits(numeric, Chars) ->
    (Chars div 3) * 10 + case Chars rem 3 of 0 -> 0; 1 -> 4; _ -> 7 end;
payload_bits(alphanumeric, Chars) ->
    (Chars div 2) * 11 + (Chars rem 2) * 6;
payload_bits(byte, Chars) ->
    Chars * 8.

%%% ===================================================================
%%% The bitstream and the codewords
%%% ===================================================================

%% The codewords of the symbol: the stream of 7.4.1 filled to the capacity of
%% the version by the terminator and the pad codewords of 7.4.9 and 7.4.10,
%% and the correction words the Reed–Solomon code adds to them.
-spec codewords(numeric | alphanumeric | byte, binary(), version(), ecc_level()) ->
        binary().
codewords(Mode, Text, Version, Level) ->
    {Total, DataNum} = maps:get({Version, Level}, ?ECC),
    Room = data_bits(Version, Level),
    % The word of the square block carries its four bits at the top of the
    % byte and nothing below them: the stream fills the room it has, and the
    % four bits the block cannot hold stay light (table 1, note a).
    Padded = <<(pad(stream(Mode, Text, Version), Version, Room))/bitstring,
               0:(square_bits(Version, Level))>>,
    Data = binary:part(Padded, 0, DataNum),
    <<Data/binary, (rs:parity(Data, Total - DataNum))/binary>>.

-spec stream(numeric | alphanumeric | byte, binary(), version()) -> bitstring().
stream(Mode, Text, Version) ->
    Indicator = case Version of
                    m1 -> <<>>;
                    _ -> <<(indicator(Mode)):(indicator_bits(Version))>>
                end,
    Count = count_bits(Mode, Version),
    <<Indicator/bitstring, (byte_size(Text)):Count, (mode_bits(Mode, Text))/bitstring>>.

indicator(numeric) -> 2#0;
indicator(alphanumeric) -> 2#1;
indicator(byte) -> 2#10.

indicator_bits(m2) -> 1;
indicator_bits(m3) -> 2;
indicator_bits(m4) -> 3.

mode_bits(numeric, Text) -> numeric_bits(Text, <<>>);
mode_bits(alphanumeric, Text) -> alphanumeric_bits(Text, <<>>);
mode_bits(byte, Text) -> Text.

numeric_bits(<<A, B, C, Rest/binary>>, Acc) ->
    Value = (A - $0) * 100 + (B - $0) * 10 + (C - $0),
    numeric_bits(Rest, <<Acc/bitstring, Value:10>>);
numeric_bits(<<A, B>>, Acc) ->
    numeric_bits(<<>>, <<Acc/bitstring, ((A - $0) * 10 + (B - $0)):7>>);
numeric_bits(<<A>>, Acc) ->
    numeric_bits(<<>>, <<Acc/bitstring, (A - $0):4>>);
numeric_bits(<<>>, Acc) ->
    Acc.

alphanumeric_bits(<<A, B, Rest/binary>>, Acc) ->
    Value = alphanumeric_value(A) * 45 + alphanumeric_value(B),
    alphanumeric_bits(Rest, <<Acc/bitstring, Value:11>>);
alphanumeric_bits(<<A>>, Acc) ->
    alphanumeric_bits(<<>>, <<Acc/bitstring, (alphanumeric_value(A)):6>>);
alphanumeric_bits(<<>>, Acc) ->
    Acc.

alphanumeric_value(C) when C >= $0, C =< $9 -> C - $0;
alphanumeric_value(C) when C >= $A, C =< $Z -> C - $A + 10;
alphanumeric_value($ ) -> 36;
alphanumeric_value($$) -> 37;
alphanumeric_value($%) -> 38;
alphanumeric_value($*) -> 39;
alphanumeric_value($+) -> 40;
alphanumeric_value($-) -> 41;
alphanumeric_value($.) -> 42;
alphanumeric_value($/) -> 43;
alphanumeric_value($:) -> 44.

%% The terminator of the version, then the pad codewords up to the capacity.
%% The terminator is left out when the room which is left is smaller than it,
%% as 7.4.9 allows.
-spec pad(bitstring(), version(), non_neg_integer()) -> bitstring().
pad(Stream, Version, Capacity) ->
    Terminator = maps:get(Version, ?TERMINATOR_BITS),
    Filled = case Capacity - bit_size(Stream) >= Terminator of
                 true -> <<Stream/bitstring, 0:Terminator>>;
                 false -> Stream
             end,
    fill(Filled, Capacity, ?PAD_CODEWORDS).

%% The stream is first brought to a byte boundary with zeros, and whole pad
%% codewords join it only while one fits whole.  What is left below that is
%% zeros: where the room ends in the middle of a word, as it does for the
%% four-bit final word of M1 and M3, the standard asks that word to read as
%% zeros rather than as the cut half of a pad (7.4.10).
fill(Stream, Capacity, Pads) ->
    Align = min((8 - bit_size(Stream) rem 8) rem 8, Capacity - bit_size(Stream)),
    add_pads(<<Stream/bitstring, 0:Align>>, Capacity, Pads).

add_pads(Stream, Capacity, _Pads) when bit_size(Stream) + 8 > Capacity ->
    <<Stream/bitstring, 0:(Capacity - bit_size(Stream))>>;
add_pads(Stream, Capacity, [Pad | Rest]) ->
    add_pads(<<Stream/bitstring, Pad>>, Capacity, Rest ++ [Pad]).

%%% ===================================================================
%%% The matrix
%%% ===================================================================

%% A module is 1 dark, 0 light, or `undefined' while the coding area is still
%% empty.  The matrix is its size and its rows, each row a tuple.
-type matrix() :: {pos_integer(), [tuple()]}.

%% The four masks are painted one after another and the best of them is kept.
%% The standard does not score a Micro QR symbol by its runs and blocks of
%% modules but by the dark modules of its two borders which carry no timing
%% pattern: the more of them the better, since they hold the quiet zone off
%% the coding area (7.8.3.2).
-spec choose_mask(matrix(), [{non_neg_integer(), non_neg_integer()}],
                  pos_integer()) -> 0..3.
choose_mask(Placed, Area, Modules) ->
    Scores = [{border_score(apply_mask(Placed, Area, Mask, Modules), Modules), Mask}
              || Mask <- lists:seq(0, 3)],
    {_Score, Mask} = lists:max(Scores),
    Mask.

%% The two borders which carry no timing pattern of their own: the right edge
%% and the bottom edge, each of them without the module where the timing
%% pattern of the other one ends (7.8.3.2).
border_score({Modules, Rows}, Modules) ->
    Right = lists:sum([module_value(lists:nth(Y + 1, Rows), Modules - 1)
                       || Y <- lists:seq(1, Modules - 1)]),
    BottomRow = lists:nth(Modules, Rows),
    Bottom = lists:sum([module_value(BottomRow, X)
                        || X <- lists:seq(1, Modules - 1)]),
    min(Right, Bottom) * 16 + max(Right, Bottom).

module_value(Row, X) ->
    case erlang:element(X + 1, Row) of
        undefined -> 0;
        Value -> Value
    end.

%% The matrix with its functional patterns and the codewords placed among
%% them, before any masking, and the positions the codewords fill.
-spec placed(binary(), version(), ecc_level(), pos_integer()) ->
        {matrix(), [{non_neg_integer(), non_neg_integer()}]}.
placed(Codewords, Version, Level, Modules) ->
    Grid = function_patterns(Modules),
    Bits = codeword_bits(Codewords, Version, Level),
    Area = coding_area(Grid, Modules),
    {put_modules(Grid, [{X, Y, Bit} || {{X, Y}, Bit} <- lists:zip(Area, Bits)]),
     Area}.

%% The positions of the coding area, in the order the codewords fill them:
%% the zigzag of 7.7.3 with the functional patterns left out.
coding_area({Modules, Rows}, Modules) ->
    [{X, Y} || {X, Y} <- zigzag(Modules),
               erlang:element(X + 1, lists:nth(Y + 1, Rows)) =:= undefined].

-spec function_patterns(pos_integer()) -> matrix().
function_patterns(Modules) ->
    Empty = [list_to_tuple(lists:duplicate(Modules, undefined))
             || _ <- lists:seq(1, Modules)],
    lists:foldl(fun(Pattern, Grid) -> put_modules(Grid, Pattern) end,
                {Modules, Empty},
                [finder_pattern(), separator_pattern(Modules),
                 timing_pattern(Modules), format_area()]).

%% The single finder pattern of the symbology, in the upper left corner
%% (6.3.3.2).
finder_pattern() ->
    [{X, Y, case {X, Y} of
                {_, 0} -> 1; {_, 6} -> 1; {0, _} -> 1; {6, _} -> 1;
                _ when X >= 2, X =< 4, Y >= 2, Y =< 4 -> 1;
                _ -> 0
            end}
     || X <- lists:seq(0, 6), Y <- lists:seq(0, 6)].

%% The light band between the finder and the coding area, 6.3.4.
separator_pattern(_Modules) ->
    [{X, 7, 0} || X <- lists:seq(0, 7)] ++ [{7, Y, 0} || Y <- lists:seq(0, 6)].

%% The timing patterns: along the top row from the separator to the right edge
%% and along the left column to the bottom edge, 6.3.5.
timing_pattern(Modules) ->
    [{X, 0, (X + 1) rem 2} || X <- lists:seq(8, Modules - 1)] ++
    [{0, Y, (Y + 1) rem 2} || Y <- lists:seq(8, Modules - 1)].

%% The area the format information takes, kept empty until the mask is known
%% (7.9.2, figure 25).
%% The area is marked with an atom of its own so that the codewords keep out
%% of it; the mark is replaced by the bits themselves later.
format_area() ->
    [{X, 8, format} || X <- lists:seq(1, 8)] ++
    [{8, Y, format} || Y <- lists:seq(1, 7)].

%% The row of the matrix with the number Index replaced by Row.
put_row(Index, Row, Rows) ->
    {Head, [_Old | Tail]} = lists:split(Index - 1, Rows),
    Head ++ [Row | Tail].

-spec put_modules(matrix(), [{non_neg_integer(), non_neg_integer(), module()}]) ->
        matrix().
put_modules({Modules, Rows}, Places) ->
    {Modules, lists:foldl(fun({X, Y, Value}, Acc) ->
                                  put_row(Y + 1,
                                          erlang:setelement(X + 1,
                                                            lists:nth(Y + 1, Acc),
                                                            Value),
                                          Acc)
                          end, Rows, Places)}.

%% The codewords stand in columns two modules wide, starting at the lower
%% right corner and running up and down, right to left (7.7.3).  The left
%% column and the top row are timing patterns rather than data, so the zigzag
%% stops before them.
%% The bits of the codewords in the order they are placed.  The one codeword
%% of M1 and M3 which stands in a square block gives only its four upper bits
%% to the symbol, which is why those versions hold four modules less than the
%% usual eight per codeword.
codeword_bits(Codewords, Version, Level) ->
    Square = square_block(Version, Level),
    Blocks = [case Index of
                  Square -> 4;
                  _ -> 8
              end || Index <- lists:seq(1, byte_size(Codewords))],
    lists:flatmap(fun({Byte, Width}) ->
                          <<High:Width, _/bitstring>> = <<Byte>>,
                          [B || <<B:1>> <= <<High:Width>>]
                  end, lists:zip(binary_to_list(Codewords), Blocks)).

%% The number of the codeword which stands in the square block, by version
%% and level (7.7.3).
square_block(Version, Level) ->
    maps:get({Version, Level}, ?SQUARE_BLOCKS, undefined).

zigzag(Modules) ->
    lists:flatmap(fun({X, Direction}) -> column_pair(Modules, X, Direction) end,
                  pairs(Modules, Modules - 1, up, [])).

%% The pairs of columns the zigzag walks, from the right edge to the left,
%% with the direction the rows are read in.
pairs(_Modules, X, _Direction, Acc) when X < 1 ->
    lists:reverse(Acc);
pairs(Modules, X, Direction, Acc) ->
    pairs(Modules, X - 2, other(Direction), [{X, Direction} | Acc]).

other(up) -> down;
other(down) -> up.

column_pair(Modules, X, up) ->
    [{C, Y} || Y <- lists:seq(Modules - 1, 0, -1), C <- [X, X - 1]];
column_pair(Modules, X, down) ->
    [{C, Y} || Y <- lists:seq(0, Modules - 1), C <- [X, X - 1]].

%% The mask is applied to the coding area only; the functional patterns keep
%% their own modules (7.8.1).
-spec apply_mask(matrix(), [{non_neg_integer(), non_neg_integer()}], 0..3,
                 pos_integer()) -> matrix().
apply_mask({Modules, Rows}, Area, Mask, Modules) ->
    Fun = lists:nth(Mask + 1, ?MASKS),
    {Modules, lists:foldl(fun({X, Y}, Acc) ->
                                  Row = lists:nth(Y + 1, Acc),
                                  Value = erlang:element(X + 1, Row),
                                  Flipped = case Fun(Y, X) of
                                                true -> 1 - Value;
                                                false -> Value
                                            end,
                                  put_row(Y + 1,
                                          erlang:setelement(X + 1, Row, Flipped),
                                          Acc)
                          end, Rows, Area)}.

%% The format information: five bits of data — the number of the symbol and
%% the number of the mask — the ten correction bits of the BCH code over
%% them, and the mask of 7.9.2 on top of the whole.
-spec paint_format(matrix(), 0..7, 0..3, pos_integer()) -> matrix().
paint_format({Modules, Rows}, Number, Mask, Modules) ->
    Bits = format_bits(Number bsl 2 bor Mask),
    Places = [{X, 8, Bit} || {X, Bit} <-
                lists:zip(lists:seq(1, 8), lists:sublist(Bits, 8))] ++
             [{8, Y, Bit} || {Y, Bit} <-
                lists:zip(lists:seq(7, 1, -1), lists:sublist(Bits, 9, 7))],
    put_modules({Modules, Rows}, Places).

%% The 15 bits of the BCH (15, 5) code: the five bits of data, the ten
%% correction bits which the division by the generator of appendix C leaves
%% behind, and the fixed mask on top of the whole.
-spec format_bits(0..31) -> [0 | 1].
format_bits(Data) ->
    Value = ((Data bsl 10) bor remainder(Data bsl 10)) bxor ?FORMAT_MASK,
    [B || <<B:1>> <= <<Value:15>>].

%% The remainder of the division by the generator: its leading term is
%% brought down to every bit of the data, from the fourteenth one to the
%% tenth, and what is left below them is the correction.
remainder(Value) ->
    remainder(Value, 4).

remainder(Value, Step) when Step < 0 ->
    Value;
remainder(Value, Step) ->
    case Value band (1 bsl (10 + Step)) of
        0 -> remainder(Value, Step - 1);
        _ -> remainder(Value bxor (?BCH_GENERATOR bsl Step), Step - 1)
    end.

%%% ===================================================================
%%% The picture
%%% ===================================================================

%% The bitmap of the matrix with its quiet zone around it: one bit per module,
%% dark being 1.
-spec render(matrix(), pos_integer(), pos_integer()) -> bitstring().
render({Modules, Rows}, Modules, Quiet) ->
    Body = [begin
                << <<(case erlang:element(X + 1, Row) of
                          undefined -> 0;
                          V -> V
                      end):1>> || X <- lists:seq(0, Modules - 1)>>
            end || Row <- Rows],
    QuietRows = lists:duplicate(Quiet, <<0:(Modules + 2 * Quiet)>>),
    list_to_bitstring([QuietRows,
                       [<<0:Quiet, Row/bitstring, 0:Quiet>> || Row <- Body],
                       QuietRows]).

%% How many modules the error correction of a version and level brings back:
%% half of its correction words, a word being eight modules.
-spec recovery(version(), ecc_level()) -> non_neg_integer().
recovery(Version, Level) ->
    {Total, Data} = maps:get({Version, Level}, ?ECC),
    ((Total - Data) div 2) * 8.
