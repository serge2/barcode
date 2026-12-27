-module(itf_decor).

%% The painting engine of the interleaved 2 of 5 decorators.  Those coders
%% answer with a single row of modules — the symbology has no guard columns
%% reaching below the body — and the engine paints that row larger, in the
%% colors a caller asks for, with the human readable digits written under it.
%%
%% The text is drawn in the OCR-B face the EAN decorators use, spread across
%% the width the bars occupy, one size for every character of it.  The room a
%% group of characters has bounds the text from above only: a symbol of two
%% characters has a wide room and no right to a giant glyph, so the engine also
%% keeps the text under half the height of the bars.  The standard
%% leaves the human readable interpretation of this symbology to the
%% application, so the engine only asks whether it is wanted at all.
%%
%% A symbol whose map carries `bearer_zone' gets the bearer bars of an ITF-14
%% carton: the two vertical bars are already in the row the coder answered
%% with, and the engine adds the horizontal band above the body and the one
%% below it.  The frame closes the body off, and the digits of the text stand
%% under the lower band, spread across the room between the vertical bars.
%% GS1 5.3.2.4 asks the frame to surround the symbol together with its quiet
%% zones, and leaves at least 1.02 millimetre between the lower band and the
%% human readable characters — that is the gap of one module the engine keeps.
%%
%% The settings are:
%% the scale             - pixels per module
%% the bar_height        - the body of the bars, in modules
%% the bearer            - the thickness of the horizontal bands, in modules,
%%                         or `auto' to take it from the map of the symbol
%% the background        - the color of a light module
%% the foreground        - the color of a dark module and of the text
%% the hri               - whether to write the encoded digits under the bars

-export([paint/2]).

-type color() :: {0..255, 0..255, 0..255}.


-spec paint({pos_integer(), pos_integer(), bitstring(), map()}, map()) ->
        {pos_integer(), pos_integer(), binary()} | no_return().
paint({Width, 1, Bitmap, Info}, Options) ->
    O = check_colors(parse_options(Options)),
    check_bearer(O, Info),
    Scale = maps:get(scale, O),
    BarHeight = maps:get(bar_height, O) * Scale,
    Foreground = maps:get(foreground, O),
    Background = maps:get(background, O),
    ImageWidth = Width * Scale,
    BearerModules = bearer_modules(maps:get(bearer, O), Info),
    Bearer = BearerModules * Scale,
    Columns = bearer_columns(Bitmap, Info),
    Text = maps:get(text, Info, undefined),
    TextRows = text_rows(Text, Bitmap, Scale, O, ImageWidth, Columns, BarHeight div 2),
    TextHeight = length(TextRows),
    Gap = case TextRows of
              [] -> 0;
              _ -> Scale
          end,
    Rows = lists:append(
             [[solid_row(ImageWidth, Foreground) || _ <- lists:seq(1, Bearer)],
              [bar_row(Bitmap, Scale, Foreground, Background)
               || _ <- lists:seq(1, BarHeight)],
              [solid_row(ImageWidth, Foreground) || _ <- lists:seq(1, Bearer)],
              [solid_row(ImageWidth, Background) || _ <- lists:seq(1, Gap)],
              TextRows]),
    {ImageWidth, Bearer + BarHeight + Bearer + Gap + TextHeight,
     iolist_to_binary(Rows)};
paint({_, Height, _, _}, _Options) when Height =/= 1 ->
    error({invalid_symbol, Height}).

%%% ===================================================================
%%% The settings
%%% ===================================================================

-spec options() -> map().
options() ->
    #{scale => 4,
      bar_height => 30,
      bearer => auto,
      background => {255, 255, 255},
      foreground => {0, 0, 0},
      hri => false}.

-spec parse_options(map()) -> map().
parse_options(Options) ->
    maps:fold(fun check_option/3, options(), Options).

-spec check_option(atom(), term(), map()) -> map().
check_option(scale, Value, Acc) when is_integer(Value), Value >= 1, Value =< 64 ->
    Acc#{scale => Value};
check_option(bar_height, Value, Acc) when is_integer(Value), Value >= 1 ->
    Acc#{bar_height => Value};
check_option(hri, Value, Acc) when is_boolean(Value) ->
    Acc#{hri => Value};
check_option(bearer, auto, Acc) ->
    Acc#{bearer => auto};
check_option(bearer, Value, Acc) when is_integer(Value), Value >= 0, Value =< 64 ->
    Acc#{bearer => Value};
check_option(background, Value, Acc) ->
    check_color(background, Value, Acc);
check_option(foreground, Value, Acc) ->
    check_color(foreground, Value, Acc);
check_option(Name, Value, _Acc) ->
    error({invalid_option, Name, Value}).

%% The bars are the dark of the picture and the background its light, as the
%% symbology asks for; a picture where the bars are the lighter of the two is
%% not a symbol, however well the row of modules is scaled.
check_colors(#{foreground := Foreground, background := Background} = O) ->
    case shade(Foreground) < shade(Background) of
        true ->
            O;
        false ->
            error({invalid_option, contrast, #{foreground => Foreground,
                                               background => Background}})
    end.

%% How dark a color is, on the scale the lightness of a picture is usually
%% weighed on.
shade({R, G, B}) ->
    (2990 * R + 5870 * G + 1140 * B) div 10000.

%% The horizontal bands belong to a symbol which has a bearer zone; a caller
%% may name their thickness for such a symbol, but not ask for bands around a
%% symbol which has none.
check_bearer(O, Info) ->
    case maps:get(bearer, O) of
        auto ->
            ok;
        _ ->
            maps:get(bearer_zone, Info, 0) =/= 0
                orelse error({invalid_option, bearer, maps:get(bearer, O)})
    end.


-spec check_color(atom(), term(), map()) -> map().
check_color(Name, Value, Acc) when is_tuple(Value), tuple_size(Value) == 3 ->
    case [C || C <- tuple_to_list(Value), not is_integer(C) orelse C < 0 orelse C > 255] of
        [] -> Acc#{Name => Value};
        _ -> error({invalid_option, Name, Value})
    end;
check_color(Name, Value, _Acc) ->
    error({invalid_option, Name, Value}).

%%% ===================================================================
%%% The painting
%%% ===================================================================

%% The thickness of the horizontal bands: what the caller asks for, or what
%% the map of the symbol says.  GS1 5.3.2.4 knows two cases, a band of 4.83
%% millimetre for a printing plate and one of at least twice the narrow bar
%% for a plateless method, so the caller may name the thickness itself.
-spec bearer_modules(auto | non_neg_integer(), map()) -> non_neg_integer().
bearer_modules(auto, Info) -> maps:get(bearer_zone, Info, 0);
bearer_modules(Modules, _Info) -> Modules.

%% The vertical bars the row of the coder already carries: the dark run at its
%% two ends.  A symbol without a bearer zone has none, even though its first
%% module is dark — that one is a bar of the body.
-spec bearer_columns(bitstring(), map()) -> non_neg_integer().
bearer_columns(Bitmap, Info) ->
    case maps:get(bearer_zone, Info, 0) of
        0 ->
            0;
        _ ->
            length(lists:takewhile(fun(B) -> B =:= 1 end, [B || <<B:1>> <= Bitmap]))
    end.

%% One row of the body: every module becomes a block of `Scale' pixels.
-spec bar_row(bitstring(), pos_integer(), color(), color()) -> iolist().
bar_row(Row, Scale, Foreground, Background) ->
    [lists:duplicate(Scale, color_bytes(module_color(Bit, Foreground, Background)))
     || <<Bit:1>> <= Row].

-spec module_color(0 | 1, color(), color()) -> color().
module_color(1, Foreground, _Background) -> Foreground;
module_color(0, _Foreground, Background) -> Background.

-spec solid_row(pos_integer(), color()) -> iolist().
solid_row(ImageWidth, Color) ->
    [color_bytes(Color) || _ <- lists:seq(1, ImageWidth)].

-spec color_bytes(color()) -> binary().
color_bytes({R, G, B}) ->
    <<R, G, B>>.

%%% ===================================================================
%%% The text under the bars
%%% ===================================================================

%% The rows of the human readable text: the characters of the symbol spread
%% across the room the text has, in the largest size that fits it.  The face
%% knows the digits and the printable characters of Latin-1, so a text is
%% drawn as far as it speaks them; a character without a glyph — a control
%% character of a code 128, say — is left out, and a text made only of them
%% leaves the bars alone.
-spec text_rows(binary() | undefined, bitstring(), pos_integer(), map(),
                pos_integer(), non_neg_integer(), pos_integer()) -> [iolist()].
text_rows(undefined, _Bitmap, _Scale, _O, _ImageWidth, _BearerModules, _MaxHeight) ->
    [];
text_rows(Text, Bitmap, Scale, O, ImageWidth, BearerModules, MaxHeight) ->
    Chars = [C || C <- binary_to_list(Text), ocrb_font:index(C) =/= error],
    case maps:get(hri, O) of
        false ->
            [];
        true when Chars =:= [] ->
            [];
        true ->
            Span = text_span(Bitmap, Scale, BearerModules),
            {W, H} = ocrb_text:fit_size([{bars, Chars}], #{bars => Span}, MaxHeight),
            Placements = spread(Chars, Span, W),
            Glyphs = ocrb_text:glyphs(Placements, W, H),
            [blend_row(ocrb_text:row(R, Placements, W, Glyphs, ImageWidth),
                       maps:get(foreground, O), maps:get(background, O))
             || R <- lists:seq(0, H - 1)]
    end.

%% The room the text has: the width between the two vertical bearer bars, so
%% that the digits never sit over the frame.  Without a bearer zone the digits
%% go from the first dark module of the row to the last one, the quiet zone
%% left out.
-spec text_span(bitstring(), pos_integer(), non_neg_integer()) ->
        {non_neg_integer(), non_neg_integer()}.
text_span(Bitmap, Scale, BearerModules) when BearerModules > 0 ->
    {BearerModules * Scale, (bit_size(Bitmap) - BearerModules) * Scale};
text_span(Bitmap, Scale, 0) ->
    bars_span(Bitmap, Scale).

%% The width the bars occupy, in pixels: from the first dark module of the row
%% to the last one, the quiet zone left out.
-spec bars_span(bitstring(), pos_integer()) -> {non_neg_integer(), non_neg_integer()}.
bars_span(Bitmap, Scale) ->
    Dark = [M || {M, 1} <- lists:zip(lists:seq(0, bit_size(Bitmap) - 1),
                                     [B || <<B:1>> <= Bitmap])],
    {hd(Dark) * Scale, (lists:last(Dark) + 1) * Scale}.

%% The digits spread edge to edge across the span, the space between them
%% shared out.
-spec spread([char()], {non_neg_integer(), non_neg_integer()}, pos_integer()) ->
        [{non_neg_integer(), char()}].
spread([D], {X0, X1}, W) ->
    [{X0 + max(0, X1 - X0 - W) div 2, D}];
spread(Digits, {X0, X1}, W) ->
    N = length(Digits),
    Slack = max(0, (X1 - X0) - N * W),
    [{X0 + (Slack * I) div (N - 1) + I * W, D}
     || {I, D} <- lists:zip(lists:seq(0, N - 1), Digits)].

%% One row of the text: the ink of the digits blended over the background.
-spec blend_row([0 .. 255], color(), color()) -> iolist().
blend_row(Coverage, Foreground, Background) ->
    [color_bytes(blend(Foreground, Background, C)) || C <- Coverage].

-spec blend(color(), color(), 0 .. 255) -> color().
blend({FR, FG, FB}, {BR, BG, BB}, C) ->
    {mix(FR, BR, C), mix(FG, BG, C), mix(FB, BB, C)}.

-spec mix(0 .. 255, 0 .. 255, 0 .. 255) -> 0 .. 255.
mix(F, B, C) ->
    B + (F - B) * C div 255.
