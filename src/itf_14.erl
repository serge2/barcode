-module(itf_14).

-export([
         encode/1
        ]).

-define(CHARSET, "0123456789").
-define(SCHEMA,
        {
         [n,n,w,w,n],             % n = 1bit w = 3bit
         [w,n,n,n,w],
         [n,w,n,n,w],
         [w,w,n,n,n],
         [n,n,w,n,w],
         [w,n,w,n,n],
         [n,w,w,n,n],
         [n,n,n,w,w],
         [w,n,n,w,n],
         [n,w,n,w,n]
        }).
-define(START_SCHEMA, [n,n,n,n]).
-define(STOP_SCHEMA,  [w,n,n]).

-define(QUIET_ZONE_SIZE, 10).

%% The thickness of the bearer bars, in modules: the two vertical bars at the
%% ends of the symbol, and the horizontal ones the decorator draws above and
%% below the body.
-define(BEARER_ZONE_SIZE, 5).

%% The coder answers with one row of modules — the bearer bars at the ends
%% included — and the text it encoded; the height, the bearer band and the
%% colors are the business of `itf_14_decor'.  The text is a GTIN-14, the
%% fourteen digits closed by the check digit of GS1 7.9: a number that does
%% not close is refused, since a carton carrying a wrong check digit is a
%% carton no reader accepts.
-spec encode(Text) -> {Width, Height, BarCodeBitmap, Info} | no_return() when
  Text :: binary(), Width :: pos_integer(),
  Height :: pos_integer(), BarCodeBitmap :: bitstring(), Info :: map().
encode(Text) when not is_binary(Text) ->
    error(incorrect_text);
encode(Text) ->
    Chars = string:to_graphemes(Text),
    length(Chars) == 14 orelse error(incorrect_text),
    lists:all(fun(Ch) -> is_member(Ch, ?CHARSET) end, Chars) orelse error(incorrect_text),
    Values = [value(Ch, ?CHARSET) || Ch <- Chars],
    check_digit:valid(Values) orelse error({invalid_check_digit, Text}),
    Bitstring = loop(Chars, [], gen_code(?START_SCHEMA)),
    BitstringWithBearerZone = <<-1:?BEARER_ZONE_SIZE, Bitstring/bits, -1:?BEARER_ZONE_SIZE>>,
    Width = bit_size(BitstringWithBearerZone),
    {Width, 1, BitstringWithBearerZone,
     #{text => Text, bearer_zone => ?BEARER_ZONE_SIZE}}.

loop([Ch1, Ch2 | Rest], Values, BinAcc) ->
    Value1 = value(Ch1, ?CHARSET),
    Value2 = value(Ch2, ?CHARSET),
    Schema1 = translate(Value1),
    Schema2 = translate(Value2),
    CodeBits = gen_code(merge_schemas(Schema1, Schema2)),
    loop(Rest, [Value2, Value1 | Values], <<BinAcc/bits, CodeBits/bits>>);

loop([] = _Chars, _Values, BinAcc) ->
    add_quiet_zone(<<BinAcc/bits, (gen_code(?STOP_SCHEMA))/bits>>, ?QUIET_ZONE_SIZE).

merge_schemas(Schema1, Schema2) ->
    lists:foldr(fun({W1, W2}, Acc) -> [W1, W2| Acc] end, [], lists:zip(Schema1, Schema2)).

gen_code(Schema) ->
    {_, Code} = lists:foldl(fun(W, {BitType, CodeAcc}) ->
                                   {1 - BitType, <<CodeAcc/bits, (gen(BitType, W))/bits>>}
                            end, {1, <<>>}, Schema), % Allways begins with black (1)
    Code.

gen(0, n) -> <<0:1>>;
gen(0, w) -> <<2#000:3>>;
gen(1, n) -> <<1:1>>;
gen(1, w) -> <<2#111:3>>.


-spec value(Char :: integer(), CharSet :: list(integer())) -> Value :: non_neg_integer().
value(Char, CharSet) ->
    value(Char, CharSet, 0).

value(Char, [Ch | Rest], Pos) ->
    if Char == Ch -> Pos;
       true -> value(Char, Rest, Pos + 1)
    end.

-spec translate(Value :: non_neg_integer()) -> list(n|w).
translate(Value) ->
    element(Value + 1, ?SCHEMA).

-spec is_member(Char :: integer(), CharSet :: list(integer())) -> boolean().
is_member(Char, CharSet) ->
    lists:member(Char, CharSet).

-spec add_quiet_zone(bitstring(), non_neg_integer()) -> bitstring().
add_quiet_zone(BarCodeData, QuietZoneSize) ->
    <<0:QuietZoneSize, BarCodeData/bits, 0:QuietZoneSize>>.
                                                                