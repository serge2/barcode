-module(ean_decor).

%% The painting engine of the EAN and UPC decorators.  The three decorators
%% of the main symbols (`ean_13_decor', `ean_8_decor' and `upc_a_decor') know
%% where the digits of their symbology sit in the human readable text and hand
%% that knowledge here as a split; the engine does the rest.  It takes the
%% two-row picture the coder answers with — the first row the body of the
%% symbol, the second the guard columns — and paints it again, larger and in
%% the colors a caller asks for.  The symbology is not touched: every module
%% keeps its place.
%%
%% The two decorators of the add-on symbols (`ean_2_decor' and `ean_5_decor')
%% come to the same engine by the other door, `paint_above/3': an add-on
%% answers with one row of modules, nothing reaching below its body, and the
%% standard writes its digits above the bars, one over each symbol character
%% (GS1 5.2.5).
%%
%% The bars are drawn with the proportions the standard asks for: the data
%% bars stop at the body, the guards, marked in the second row of the bitmap,
%% reach a little lower, and the digits are written under the body, inside
%% the band the guards reach into, each group in the segment its symbology
%% gives it and never over a column that reaches down into it.  A UPC-A symbol
%% marks more than the three guards in that row: the standard extends the bars
%% of its first and last digit down beside the digits standing outside them
%% (GS1 5.2.3.2), so the engine reads the guards by their place — the opening
%% run, the closing run and the run over the middle module — and not by their
%% number, and the digits of a half keep clear of those extended bars as well.
%% The digits are drawn in OCR-B,
%% the monospace face the standard asks for, and their size is the engine's
%% own business: it picks the largest size that lets every group of digits
%% fit its segment, shrinking the font masters with area averaging so the
%% text grows with the symbol, smooth and antialiased, and a caller never has
%% to name a size for it.
%%
%% The split is a map of four counts, the digits of the text from the left:
%% the ones outside the left guard, the ones under the left half, the ones
%% under the right half, and the ones outside the right guard.  EAN-13 is
%% `#{left_out => 1, left => 6, right => 6, right_out => 0}', EAN-8
%% `#{left_out => 0, left => 4, right => 4, right_out => 0}', UPC-A
%% `#{left_out => 1, left => 5, right => 5, right_out => 1}'.
%%
%% A symbology may also name how far its outside digits stand from the guards,
%% in modules: UPC-A keeps its first digit five module widths to the left of
%% the start guard and its check digit five module widths to the right of the
%% stop guard (GS1 5.2.5), so its split carries `left_out_offset => 5' and
%% `right_out_offset => 5'.  Such a digit is anchored at that distance rather
%% than centered in the quiet zone, and since one size serves every digit of
%% the symbol, the room the offset leaves is what sets the size for all of
%% them — for UPC-A four modules, which is the width the standard asks the
%% outside digits not to exceed.  EAN-13 names no offset: its leftmost digit
%% is only asked to stand to the left of the start guard, in line with the
%% others.
%%
%% The settings are:
%% the scale             - pixels per module
%% the bar_height        - the body of the bars, in modules
%% the guard_extension   - how far the guards reach below the body, in modules
%% the background        - the color of a light module and of the quiet zone
%% the foreground        - the color of a dark module and of the text
%% the hri               - whether to write the encoded digits under the bars
%%
%% The distance between the body and the text is not a setting.  The standard
%% asks for at least half a module and normally one module (GS1 5.2.5), so the
%% engine keeps it at one module of its own: whatever the scale, the text stays
%% as close to the bars as the standard likes it, and a caller cannot ask for a
%% distance that would break the rule.

-export([paint/3, paint_above/3]).
-export_type([symbol/0]).

-type color() :: {0..255, 0..255, 0..255}.

%% A symbol as the EAN coders answer with it: the width in modules, the height
%% (two rows: the body and the guard extension), the bitmap of them, and the
%% map carrying the encoded text.
-type symbol() :: {pos_integer(), pos_integer(), bitstring()}
                | {pos_integer(), pos_integer(), bitstring(), map()}.

%% The digits of the human readable text, from the left: how many sit outside
%% the left guard, how many under the left half, how many under the right
%% half, and how many outside the right guard.  The offsets, in modules, say
%% how far the outside digits stand from the guards; a symbology that names
%% none keeps its quiet zone as the segment of those digits.
-type split() :: #{left_out => non_neg_integer(),
                   left => pos_integer(),
                   right => pos_integer(),
                   right_out => non_neg_integer(),
                   left_out_offset => non_neg_integer(),
                   right_out_offset => non_neg_integer()}.

%% The runs of dark modules of the guard row: the start, the center and the
%% stop guards, each as the list of the module numbers it covers, and the runs
%% the symbology marks between them — the bars of the first and the last digit
%% of a UPC-A symbol, which the standard extends down as well (GS1 5.2.3.2).
-type runs() :: {[non_neg_integer()], [non_neg_integer()], [non_neg_integer()],
                 [[non_neg_integer()]], [[non_neg_integer()]]}.

%% The digits of an add-on symbol, in modules: where the first of them begins
%% and how far the next one stands from it, and how many the symbology carries.
%% The name a group of digits carries: one of the four segments of the text
%% under the bars, or, in an add-on symbol, the position of the character the
%% digit stands over.
-type segment() :: left_out | left | right | right_out | non_neg_integer().

-type above() :: #{first => non_neg_integer(),
                   step => pos_integer(),
                   digits => pos_integer()}.


-spec paint(symbol(), map(), split()) -> {pos_integer(), pos_integer(), binary()}.
paint({Width, 2, Bitmap, Info}, Options, Split) ->
    paint_symbol(Width, Bitmap, maps:get(text, Info, undefined),
                 parse_options(Options), Split);
paint({Width, 2, Bitmap}, Options, Split) ->
    paint_symbol(Width, Bitmap, undefined, parse_options(Options), Split).

paint_symbol(Width, Bitmap, Text, O, Split) ->
    Scale = maps:get(scale, O),
    BarHeight = maps:get(bar_height, O) * Scale,
    GuardHeight = maps:get(guard_extension, O) * Scale,
    Foreground = maps:get(foreground, O),
    Background = maps:get(background, O),
    ImageWidth = Width * Scale,
    <<Body:Width/bitstring, Guards:Width/bitstring>> = Bitmap,
    TextRows = hri_rows(Text, guard_runs(Guards), Scale, Split, O, ImageWidth),
    Gap = text_gap(Scale),
    ImageHeight = BarHeight + max(GuardHeight, Gap + length(TextRows)),
    Rows = [row(Y, Body, Guards, Scale, BarHeight, GuardHeight,
                Foreground, Background, TextRows, Gap, ImageWidth)
            || Y <- lists:seq(0, ImageHeight - 1)],
    {ImageWidth, ImageHeight, iolist_to_binary(Rows)}.

%% An add-on symbol is painted the other way round: the standard writes its
%% digits above the bars, with their upper edges level with the upper edges of
%% the bars of the main symbol (GS1 5.2.5).  The symbol carries one row of
%% modules — nothing in an add-on reaches below its body — and its digits sit
%% one over each symbol character, in the segment that character occupies.
-spec paint_above(symbol(), map(), above()) ->
        {pos_integer(), pos_integer(), binary()}.
paint_above({Width, 1, Bitmap, Info}, Options, Layout) ->
    paint_above_symbol(Width, Bitmap, maps:get(text, Info, undefined),
                       parse_options(Options), Layout);
paint_above({Width, 1, Bitmap}, Options, Layout) ->
    paint_above_symbol(Width, Bitmap, undefined, parse_options(Options), Layout).

paint_above_symbol(Width, Bitmap, Text, O, Layout) ->
    Scale = maps:get(scale, O),
    BarHeight = maps:get(bar_height, O) * Scale,
    Foreground = maps:get(foreground, O),
    Background = maps:get(background, O),
    ImageWidth = Width * Scale,
    TextRows = above_rows(Text, Layout, Scale, O, ImageWidth),
    TextHeight = length(TextRows),
    %% without the text there is no band to keep the digits off the bars
    Gap = case TextRows of
              [] -> 0;
              _ -> text_gap(Scale)
          end,
    ImageHeight = TextHeight + Gap + BarHeight,
    Rows = [above_row(Y, Bitmap, Scale, TextHeight, Gap, BarHeight,
                       Foreground, Background, TextRows, ImageWidth)
            || Y <- lists:seq(0, ImageHeight - 1)],
    {ImageWidth, ImageHeight, iolist_to_binary(Rows)}.

%%% ===================================================================
%%% The settings
%%% ===================================================================

-spec options() -> map().
options() ->
    #{scale => 4,
      bar_height => 60,
      guard_extension => 5,
      background => {255, 255, 255},
      foreground => {0, 0, 0},
      hri => true}.

-spec parse_options(map()) -> map().
parse_options(Options) when is_map(Options) ->
    maps:fold(fun check_option/3, options(), Options);
parse_options(Options) ->
    error({invalid_options, Options}).

-spec check_option(atom(), term(), map()) -> map().
check_option(scale, Value, Acc) when is_integer(Value), Value >= 1, Value =< 64 ->
    Acc#{scale => Value};
check_option(bar_height, Value, Acc) when is_integer(Value), Value >= 1 ->
    Acc#{bar_height => Value};
check_option(guard_extension, Value, Acc) when is_integer(Value), Value >= 0 ->
    Acc#{guard_extension => Value};
check_option(hri, Value, Acc) when is_boolean(Value) ->
    Acc#{hri => Value};
check_option(background, Value, Acc) ->
    case is_color(Value) of
        true -> Acc#{background => Value};
        false -> error({invalid_option, background, Value})
    end;
check_option(foreground, Value, Acc) ->
    case is_color(Value) of
        true -> Acc#{foreground => Value};
        false -> error({invalid_option, foreground, Value})
    end;
check_option(Name, Value, _Acc) ->
    error({invalid_option, Name, Value}).

-spec is_color(term()) -> boolean().
is_color({R, G, B}) when is_integer(R), R >= 0, R =< 255,
                         is_integer(G), G >= 0, G =< 255,
                         is_integer(B), B >= 0, B =< 255 ->
    true;
is_color(_) ->
    false.

%% The free band between the bottom of the body and the top of the digits, in
%% pixels.  GS1 5.2.5 asks for at least half a module and says that normally
%% the minimum is one module, "which is close enough to keep the human readable
%% interpretation associated with the symbol".  One module it is, whatever the
%% scale: the space grows with the symbol, as the bars and the digits do.
-spec text_gap(pos_integer()) -> pos_integer().
text_gap(Scale) ->
    Scale.

%%% ===================================================================
%%% The guards of the second row
%%% ===================================================================

-spec guard_runs(bitstring()) -> runs().
guard_runs(Guards) ->
    case runs([B || <<B:1>> <= Guards], 0, [], []) of
        [] ->
            error({invalid_symbol, guards, Guards});
        [Start | Rest] ->
            % The guards are the run the symbol opens with, the run it closes
            % with, and the run the middle module of the symbol falls in.  A
            % UPC-A symbol marks the bars of its first and last digit too, so
            % the row carries more than the three guards: those runs are kept
            % apart, the digits of a half have to keep clear of them as well.
            Center = center_run(Rest, bit_size(Guards) div 2),
            Stop = lists:last(Rest),
            {Start, Center, Stop,
             between(Rest, lists:last(Start), hd(Center)),
             between(Rest, lists:last(Center), hd(Stop))}
    end.

%% The runs of the second row lying strictly between two modules.
-spec between([[non_neg_integer()]], non_neg_integer(), non_neg_integer()) ->
        [[non_neg_integer()]].
between(Runs, From, To) ->
    [Run || Run <- Runs, hd(Run) > From, lists:last(Run) < To].

%% The one run of the second row a given module falls in.
-spec center_run([[non_neg_integer()]], non_neg_integer()) -> [non_neg_integer()].
center_run(Runs, Module) ->
    case [Run || Run <- Runs, lists:member(Module, Run)] of
        [Center] -> Center;
        _ -> error({invalid_symbol, guards, none})
    end.

%% The runs of 1s of a row of modules, each as the list of the module numbers
%% it covers.
-spec runs([0 | 1], non_neg_integer(), [non_neg_integer()], [[non_neg_integer()]]) ->
        [[non_neg_integer()]].
runs([1 | Rest], I, Cur, Acc) ->
    runs(Rest, I + 1, [I | Cur], Acc);
runs([0 | Rest], I, [], Acc) ->
    runs(Rest, I + 1, [], Acc);
runs([0 | Rest], I, Cur, Acc) ->
    runs(Rest, I + 1, [], [lists:reverse(Cur) | Acc]);
runs([], _I, [], Acc) ->
    lists:reverse(Acc);
runs([], _I, Cur, Acc) ->
    lists:reverse([lists:reverse(Cur) | Acc]).

%%% ===================================================================
%%% The painting
%%% ===================================================================

%% One row of the picture.  The first `BarHeight' rows are the body of the
%% symbol; the next `GuardHeight' rows carry the guards, and the text rows,
%% which start `Gap' pixels below the body, fall inside that band: the guards
%% reach down beside the digits, as the standard draws them.
-spec row(non_neg_integer(), bitstring(), bitstring(), pos_integer(),
          pos_integer(), pos_integer(), color(), color(), [[0 | 1]],
          pos_integer(), pos_integer()) -> iolist().
row(Y, Body, _Guards, Scale, BarHeight, _GuardHeight, Foreground, Background,
    _TextRows, _Gap, _ImageWidth) when Y < BarHeight ->
    bar_row(Body, Scale, Foreground, Background);
row(Y, Body, Guards, Scale, BarHeight, GuardHeight, Foreground, Background,
    TextRows, Gap, ImageWidth) ->
    GuardRow = case Y < BarHeight + GuardHeight of
                   true -> Guards;
                   false -> undefined
               end,
    Index = Y - BarHeight - Gap,
    TextRow = case Index >= 0 andalso Index < length(TextRows) of
                  true -> lists:nth(Index + 1, TextRows);
                  false -> undefined
              end,
    pixel_row(Body, GuardRow, TextRow, Scale, Foreground, Background, ImageWidth).

%% One row of the body: every module becomes a block of `Scale' pixels.
-spec bar_row(bitstring(), pos_integer(), color(), color()) -> iolist().
bar_row(Row, Scale, Foreground, Background) ->
    [lists:duplicate(Scale, module_color(Bit, Foreground, Background))
     || <<Bit:1>> <= Row].

%% One row of an add-on picture: the text, then the band that keeps the digits
%% off the bars, then the body.  The text is blended over the background by the
%% coverage of the digits, as it is under the bars of the other symbologies.
-spec above_row(non_neg_integer(), bitstring(), pos_integer(), non_neg_integer(),
                pos_integer(), pos_integer(), color(), color(), [iolist()],
                pos_integer()) -> iolist().
above_row(Y, _Bitmap, _Scale, TextHeight, _Gap, _BarHeight, _Foreground,
          _Background, TextRows, _ImageWidth) when Y < TextHeight ->
    lists:nth(Y + 1, TextRows);
above_row(Y, _Bitmap, _Scale, TextHeight, Gap, _BarHeight, _Foreground,
          Background, _TextRows, ImageWidth) when Y < TextHeight + Gap ->
    [color_bytes(Background) || _ <- lists:seq(1, ImageWidth)];
above_row(_Y, Bitmap, Scale, _TextHeight, _Gap, _BarHeight, Foreground,
          Background, _TextRows, _ImageWidth) ->
    bar_row(Bitmap, Scale, Foreground, Background).

%% One row below the body: the guards reaching down and, when the text
%% reaches this far, the digits blended on top of them.  The guards are drawn
%% from the body, not from the second row: the second row only marks which
%% modules are guards, the body carries their bars and spaces, so the
%% extension keeps the 101 / 01010 / 101 shape instead of filling the whole
%% guard range.  A guard bar is solid foreground; elsewhere the foreground is
%% blended over the background by the coverage of the digit, so the edges of
%% the digits come out smooth.
-spec pixel_row(bitstring(), bitstring() | undefined, [0 .. 255] | undefined,
                pos_integer(), color(), color(), pos_integer()) -> iolist().
pixel_row(_Body, undefined, undefined, _Scale, _Foreground, Background, ImageWidth) ->
    [color_bytes(Background) || _ <- lists:seq(1, ImageWidth)];
pixel_row(Body, Guards, TextRow, Scale, Foreground, Background, ImageWidth) ->
    [pixel_color(guard_bar(Body, Guards, X, Scale), text_coverage(TextRow, X),
                 Foreground, Background)
     || X <- lists:seq(0, ImageWidth - 1)].

%% The bar of the body at a module that the second row marks as a guard: the
%% body's own bit, so the spaces inside a guard pattern stay light.
-spec guard_bar(bitstring(), bitstring(), non_neg_integer(), pos_integer()) -> 0 | 1.
guard_bar(Body, Guards, X, Scale) ->
    case guard_bit(Guards, X, Scale) of
        1 -> body_bit(Body, X div Scale);
        0 -> 0
    end.

-spec body_bit(bitstring(), non_neg_integer()) -> 0 | 1.
body_bit(Body, X) ->
    case Body of
        <<_:X/bitstring, B:1, _/bitstring>> -> B;
        _ -> 0
    end.

-spec guard_bit(bitstring() | undefined, non_neg_integer(), pos_integer()) -> 0 | 1.
guard_bit(undefined, _X, _Scale) ->
    0;
guard_bit(Guards, X, Scale) ->
    Bit = X div Scale,
    case Guards of
        <<_:Bit/bitstring, 1:1, _/bitstring>> -> 1;
        _ -> 0
    end.

%% The coverage (0..255) of the text at a pixel: 0 where there is no text row.
-spec text_coverage([0 .. 255] | undefined, non_neg_integer()) -> 0 .. 255.
text_coverage(undefined, _X) ->
    0;
text_coverage(TextRow, X) ->
    lists:nth(X + 1, TextRow).

%% The color of one module of the body: a bar is foreground, a space is
%% background.
-spec module_color(0 | 1, color(), color()) -> binary().
module_color(1, Foreground, _Background) ->
    color_bytes(Foreground);
module_color(0, _Foreground, Background) ->
    color_bytes(Background).

%% The color of a pixel below the body: a guard bar is solid foreground;
%% elsewhere the foreground is blended over the background by the coverage of
%% the digit at that pixel.
-spec pixel_color(0 | 1, 0 .. 255, color(), color()) -> binary().
pixel_color(1, _Coverage, Foreground, _Background) ->
    color_bytes(Foreground);
pixel_color(_GuardBit, Coverage, Foreground, Background) ->
    blend_color(Background, Foreground, Coverage).

%% The foreground blended over the background by a coverage of 0..255: the
%% coverage is the share of the pixel that the ink of the digit covers.
-spec blend_color(color(), color(), 0 .. 255) -> binary().
blend_color({BR, BG, BB}, {FR, FG, FB}, Coverage) ->
    <<(mix_channel(BR, FR, Coverage)), (mix_channel(BG, FG, Coverage)),
      (mix_channel(BB, FB, Coverage))>>.

%% One color channel blended by a coverage of 0..255.
-spec mix_channel(0 .. 255, 0 .. 255, 0 .. 255) -> 0 .. 255.
mix_channel(Background, Foreground, Coverage) ->
    (Background * (255 - Coverage) + Foreground * Coverage) div 255.

-spec color_bytes(color()) -> binary().
color_bytes({R, G, B}) ->
    <<R, G, B>>.

%%% ===================================================================
%%% The OCR-B digits
%%% ===================================================================

%% The digits under the bars are drawn in OCR-B, the monospace face the
%% standard asks for.  The masters live in `ocrb_font'; here they are shrunk
%% to the size the symbol needs and blended into the picture.

%% The target size of the digits: the largest width at which every group of
%% digits still fits its segment, the height following the OCR-B proportions
%% of the master cell.  A single size serves every digit of the symbol: the
%% segment that has the least room for its digits — the halves between the
%% guards, narrowed by the bars the standard extends down, or the quiet zone
%% carrying a single outside digit — sets the size for all of them, and the
%% groups with more room are spread across it.  The standard allows any
%% reasonable character size (GS1 5.2.5), so the digits shrink with the space
%% they are given instead of running over a bar.
-spec fit_size([{left_out | left | right | right_out, [char()]}], map()) ->
        {pos_integer(), pos_integer()}.
fit_size(Groups, Spans) ->
    W = lists:min([begin
                       {X0, X1} = maps:get(Name, Spans),
                       N = length(Digits),
                       (X1 - X0) div N
                   end || {Name, Digits} <- Groups, Digits =/= []]),
    case W >= 1 of
        true ->
            {W, max(1, round(W * ocrb_font:cell_h() / ocrb_font:cell_w()))};
        false ->
            error({hri_too_small, Spans})
    end.

%% The downscaled masters of the digits that appear in the text: a map from
%% the digit to its W x H coverage binary, row major.
-spec downscale_digits([{non_neg_integer(), char()}], pos_integer(),
                       pos_integer()) -> #{char() => binary()}.
downscale_digits(Placements, W, H) ->
    Masters = ocrb_font:masters(),
    CW = ocrb_font:cell_w(),
    CH = ocrb_font:cell_h(),
    lists:foldl(fun({_, D}, Acc) ->
                    case maps:is_key(D, Acc) of
                        true ->
                            Acc;
                        false ->
                            Master = binary:part(Masters, (D - $0) * CW * CH,
                                                 CW * CH),
                            maps:put(D, downscale(Master, CW, CH, W, H), Acc)
                    end
                end, maps:new(), Placements).

%% Shrink a CW x CH coverage master to W x H by area averaging: every target
%% pixel takes the coverage-weighted average of the master over the source
%% rectangle it maps to, so the digits stay smooth at any size.
-spec downscale(binary(), pos_integer(), pos_integer(), pos_integer(),
                pos_integer()) -> binary().
downscale(Master, CW, CH, W, H) ->
    list_to_binary([pixel_coverage(Master, CW, CH, W, H, TX, TY)
                    || TY <- lists:seq(0, H - 1),
                       TX <- lists:seq(0, W - 1)]).

%% The coverage of one target pixel of a downscaled glyph.  The pixel maps to
%% the source rectangle [TX*CW/W, (TX+1)*CW/W) x [TY*CH/H, (TY+1)*CH/H); the
%% coverage is the area-weighted average of the master over that rectangle, so
%% a pixel that the ink only partly covers comes out partly dark.
-spec pixel_coverage(binary(), pos_integer(), pos_integer(), pos_integer(),
                     pos_integer(), non_neg_integer(), non_neg_integer()) ->
        0 .. 255.
pixel_coverage(Master, CW, CH, W, H, TX, TY) ->
    SX0 = TX * CW / W,
    SX1 = (TX + 1) * CW / W,
    SY0 = TY * CH / H,
    SY1 = (TY + 1) * CH / H,
    MX0 = (TX * CW) div W,
    MX1 = min(CW - 1, ((TX + 1) * CW - 1) div W),
    MY0 = (TY * CH) div H,
    MY1 = min(CH - 1, ((TY + 1) * CH - 1) div H),
    {Sum, Weight} =
        lists:foldl(fun(MY, {SS, WW}) ->
                        OY = min(SY1, MY + 1) - max(SY0, MY),
                        lists:foldl(fun(MX, {SS2, WW2}) ->
                                            OX = min(SX1, MX + 1) - max(SX0, MX),
                                            Wt = OX * OY,
                                            V = binary:at(Master, MY * CW + MX),
                                            {SS2 + Wt * V, WW2 + Wt}
                                    end, {SS, WW}, lists:seq(MX0, MX1))
                    end, {0.0, 0.0}, lists:seq(MY0, MY1)),
    round(Sum / Weight).

%%% ===================================================================
%%% The text under the bars
%%% ===================================================================

%% The rows of the text, each as wide as the picture and holding the coverage
%% (0..255) of each pixel: the digits of the text, split the way the symbology
%% asks, placed in their segments and shrunk to the size that fits.
-spec hri_rows(binary() | undefined, runs(), pos_integer(), split(), map(),
               pos_integer()) -> [[0 .. 255]].
hri_rows(undefined, _Runs, _Scale, _Split, _O, _ImageWidth) ->
    [];
hri_rows(Text, Runs, Scale, Split, O, ImageWidth) ->
    case maps:get(hri, O) of
        false ->
            [];
        true ->
            Digits = [D || D <- binary_to_list(Text), D >= $0, D =< $9],
            Groups = split_digits(Digits, Split, Text),
            Spans = spans(Runs, Split, Scale, ImageWidth),
            {W, H} = fit_size(Groups, Spans),
            Placements = place(Groups, Spans, Split, W),
            Glyphs = downscale_digits(Placements, W, H),
            [text_row(R, Placements, W, Glyphs, ImageWidth)
             || R <- lists:seq(0, H - 1)]
    end.

%% The digits cut into the groups the split names, in order: outside left,
%% left half, right half, outside right.
-spec split_digits([char()], split(), binary()) ->
        [{left_out | left | right | right_out, [char()]}].
split_digits(Digits, Split, Text) ->
    Counts = [maps:get(left_out, Split, 0), maps:get(left, Split),
              maps:get(right, Split), maps:get(right_out, Split, 0)],
    case lists:sum(Counts) == length(Digits) of
        true ->
            ok;
        false ->
            error({invalid_split, Split, Text})
    end,
    Names = [left_out, left, right, right_out],
    {Groups, _Rest} = lists:foldl(fun({Name, Count}, {Acc, Rest}) ->
                                          {Group, Tail} = lists:split(Count, Rest),
                                          {[{Name, Group} | Acc], Tail}
                                  end, {[], Digits}, lists:zip(Names, Counts)),
    lists:reverse(Groups).

%% The segments of the picture in pixels: the quiet zone before the start
%% guard, the space between the start and the center guards, the space
%% between the center and the stop guards, and the quiet zone after the stop
%% guard.  Each group of digits is placed in the segment its name gives it.
%% The segments of the outside digits stop short of the guards by the offset
%% the symbology names, so the distance the standard asks for is the edge of
%% their segment, not a wish.
-spec spans(runs(), split(), pos_integer(), pos_integer()) -> map().
spans({Start, Center, Stop, Left, Right}, Split, Scale, ImageWidth) ->
    StartFirst = hd(Start),
    CenterFirst = hd(Center),
    StopFirst = hd(Stop),
    StopLast = lists:last(Stop),
    % The digits of a half keep clear of the columns that reach down into
    % their segment at both ends, so the edge digits do not touch a bar: the
    % guards, and in a UPC-A symbol the bars of its first and last digit too.
    Margin = 2 * Scale,
    LeftEdge = lists:max([lists:last(Start) | [lists:last(R) || R <- Left]]),
    RightEdge = lists:min([StopFirst | [hd(R) || R <- Right]]),
    LeftOut = maps:get(left_out_offset, Split, 0),
    RightOut = maps:get(right_out_offset, Split, 0),
    #{left_out => {0, (StartFirst - LeftOut) * Scale},
      left => {(LeftEdge + 1) * Scale + Margin,
               CenterFirst * Scale - Margin},
      right => {(lists:last(Center) + 1) * Scale + Margin,
                RightEdge * Scale - Margin},
      right_out => {(StopLast + 1 + RightOut) * Scale, ImageWidth}}.

%% The digits of each group placed in its segment.  A group whose symbology
%% names an offset to the guards is anchored at the edge of its segment next to
%% the symbol; the others are laid out across their segment as a whole.
-spec place([{segment(), [char()]}], map(), split(), pos_integer()) ->
        [{non_neg_integer(), char()}].
place(Groups, Spans, Split, W) ->
    lists:append([spread(Name, maps:get(Name, Split, 0), Digits,
                         maps:get(Name, Spans), W)
                  || {Name, Digits} <- Groups]).

%% The digits of one group across one span.  The digits of a half are spread
%% edge to edge, the space between them shared out, so the first starts at the
%% left edge of the span and the last ends at its right edge; a single one sits
%% in the middle of it.  An outside group that has an offset is anchored
%% instead, at the edge of its segment next to the symbol: the standard places
%% the right-hand side of the first digit five module widths to the left of the
%% start guard and the left-hand side of the last one five module widths to the
%% right of the stop guard (GS1 5.2.5), so those digits sit where that edge is,
%% not where the middle of the quiet zone happens to be.
-spec spread(segment(), non_neg_integer(), [char()],
             {non_neg_integer(), non_neg_integer()}, pos_integer()) ->
        [{non_neg_integer(), char()}].
spread(left_out, _Count, [], _Span, _W) ->
    [];
spread(left_out, _Offset, Digits, {_X0, X1}, W) when _Offset > 0 ->
    N = length(Digits),
    [{X1 - (N - I) * W, D} || {I, D} <- lists:zip(lists:seq(0, N - 1), Digits)];
spread(right_out, _Count, [], _Span, _W) ->
    [];
spread(right_out, _Offset, Digits, {X0, _X1}, W) when _Offset > 0 ->
    [{X0 + I * W, D} || {I, D} <- lists:zip(lists:seq(0, length(Digits) - 1), Digits)];
spread(_Name, _Count, [], _Span, _W) ->
    [];
spread(_Name, _Count, [_D] = Digits, {X0, X1}, W) ->
    [{X0 + max(0, X1 - X0 - W) div 2, D} || D <- Digits];
spread(_Name, _Count, Digits, {X0, X1}, W) ->
    N = length(Digits),
    Slack = max(0, (X1 - X0) - N * W),
    [{X0 + (Slack * I) div (N - 1) + I * W, D}
     || {I, D} <- lists:zip(lists:seq(0, N - 1), Digits)].

%% One row of the text: the coverage of each pixel of the picture.
-spec text_row(non_neg_integer(), [{non_neg_integer(), char()}], pos_integer(),
               #{char() => binary()}, pos_integer()) -> [0 .. 255].
text_row(R, Placements, W, Glyphs, ImageWidth) ->
    [coverage_at(X, Placements, W, R, Glyphs)
     || X <- lists:seq(0, ImageWidth - 1)].

%% The coverage of the text at one pixel of the picture: the glyph that
%% covers it, or 0 where no digit reaches.
-spec coverage_at(non_neg_integer(), [{non_neg_integer(), char()}],
                  pos_integer(), non_neg_integer(), #{char() => binary()}) ->
        0 .. 255.
coverage_at(X, Placements, W, R, Glyphs) ->
    case [{X0, D} || {X0, D} <- Placements, X >= X0, X < X0 + W] of
        [{X0, D} | _] ->
            binary:at(maps:get(D, Glyphs), R * W + (X - X0));
        [] ->
            0
    end.
%%% ===================================================================
%%% The text above the bars
%%% ===================================================================

%% The rows of the text of an add-on symbol, each an iolist of pixels: the
%% digits of the text, one over every symbol character, in the segment that
%% character occupies, and shrunk to the size that fits them all.
-spec above_rows(binary() | undefined, above(), pos_integer(), map(),
                 pos_integer()) -> [iolist()].
above_rows(undefined, _Layout, _Scale, _O, _ImageWidth) ->
    [];
above_rows(Text, Layout, Scale, O, ImageWidth) ->
    case maps:get(hri, O) of
        false ->
            [];
        true ->
            Digits = [D || D <- binary_to_list(Text), D >= $0, D =< $9],
            Groups = digit_groups(Digits, Layout, Text),
            Spans = above_spans(Layout, Scale),
            {W, H} = fit_size(Groups, Spans),
            Placements = place(Groups, Spans, #{}, W),
            Glyphs = downscale_digits(Placements, W, H),
            [above_text_row(R, Placements, W, Glyphs, ImageWidth,
                            maps:get(foreground, O), maps:get(background, O))
             || R <- lists:seq(0, H - 1)]
    end.

%% One row of the text above the bars: the ink of the digits blended over the
%% background, the bars not reaching this far.
-spec above_text_row(non_neg_integer(), [{non_neg_integer(), char()}],
                     pos_integer(), #{char() => binary()}, pos_integer(),
                     color(), color()) -> iolist().
above_text_row(R, Placements, W, Glyphs, ImageWidth, Foreground, Background) ->
    [pixel_color(0, coverage_at(X, Placements, W, R, Glyphs), Foreground, Background)
     || X <- lists:seq(0, ImageWidth - 1)].

%% The digits cut into groups of one, each named by the position it stands
%% over.  A text that does not carry the digits the symbology names is refused.
-spec digit_groups([char()], above(), binary()) -> [{non_neg_integer(), [char()]}].
digit_groups(Digits, Layout, Text) ->
    Count = maps:get(digits, Layout),
    Count == length(Digits) orelse error({invalid_split, Layout, Text}),
    [{I, [D]} || {I, D} <- lists:zip(lists:seq(0, Count - 1), Digits)].

%% The segment of each symbol character, in pixels: the seven modules of the
%% character itself, the delineators between the characters left out.
-spec above_spans(above(), pos_integer()) -> #{non_neg_integer() => {non_neg_integer(), non_neg_integer()}}.
above_spans(Layout, Scale) ->
    First = maps:get(first, Layout),
    Step = maps:get(step, Layout),
    maps:from_list([{I, {(First + Step * I) * Scale,
                         (First + Step * I + 7) * Scale}}
                    || I <- lists:seq(0, maps:get(digits, Layout) - 1)]).
