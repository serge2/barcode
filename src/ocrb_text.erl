-module(ocrb_text).

%% The drawing of human readable text, shared by the decorators.  The masters
%% of the OCR-B glyphs live in `ocrb_font' — the digits and the printable
%% characters of Latin-1; here they are shrunk to the size a symbol needs and
%% turned into rows of coverage that a decorator blends into its picture.
%%
%% One size serves every glyph of a symbol: `fit_size/2' takes the segments
%% the caller has cut out of the picture and answers with the largest size at
%% which every group of characters still fits its own, so the text grows with
%% the symbol and a caller never names a size for it.  The height follows the
%% band the glyphs of this text actually cover: digits alone stay as tall as
%% they always were, a text with a descender grows by that descender only.

-export([fit_size/2, glyphs/3, row/5]).

%% The target size of the text: the largest width at which every group of
%% characters still fits its segment, the height following the band of the
%% glyphs.  The segment that has the least room for its characters sets the
%% size for all of them, and the groups with more room are spread across it.
-spec fit_size([{term(), [char()]}], map()) -> {pos_integer(), pos_integer()} | no_return().
fit_size(Groups, Spans) ->
    W = lists:min([begin
                       {X0, X1} = maps:get(Name, Spans),
                       N = length(Digits),
                       (X1 - X0) div N
                   end || {Name, Digits} <- Groups, Digits =/= []]),
    case W >= 1 of
        true ->
            {Top, Bottom} = ink_band([D || {_, Digits} <- Groups, D <- Digits]),
            {W, max(1, round(W * (Bottom - Top) / ocrb_font:cell_w()))};
        false ->
            error({hri_too_small, Spans})
    end.

%% The downscaled masters of the characters that appear in the text: a map from
%% the character to its W x H coverage binary, row major.
-spec glyphs([{non_neg_integer(), char()}], pos_integer(),
             pos_integer()) -> #{char() => binary()}.
glyphs(Placements, W, H) ->
    Masters = ocrb_font:masters(),
    CW = ocrb_font:cell_w(),
    {Top, Bottom} = ink_band([D || {_, D} <- Placements]),
    lists:foldl(fun({_, D}, Acc) ->
                    case maps:is_key(D, Acc) of
                        true ->
                            Acc;
                        false ->
                            {ok, I} = ocrb_font:index(D),
                            Master = binary:part(Masters,
                                                 I * CW * ocrb_font:cell_h() + Top * CW,
                                                 (Bottom - Top) * CW),
                            maps:put(D, downscale(Master, CW, Bottom - Top, W, H), Acc)
                    end
                end, maps:new(), Placements).

%% The band of rows the glyphs of a text cover: the highest ink of any of them
%% down to the lowest, the two spaces of the face covering nothing.  A text of
%% digits covers the rows the digits have always covered.
-spec ink_band([char()]) -> {non_neg_integer(), non_neg_integer()}.
ink_band(Chars) ->
    Bands = [{Top, Bottom} || {ok, {Top, Bottom}} <- [ocrb_font:ink(C) || C <- Chars],
                              Top < Bottom],
    case Bands of
        [] ->
            {0, 1};
        _ ->
            {lists:min([Top || {Top, _} <- Bands]),
             lists:max([Bottom || {_, Bottom} <- Bands])}
    end.

%% One row of the text: the coverage of each pixel of the picture.
-spec row(non_neg_integer(), [{non_neg_integer(), char()}], pos_integer(),
          #{char() => binary()}, pos_integer()) -> [0 .. 255].
row(R, Placements, W, Glyphs, ImageWidth) ->
    [coverage_at(X, Placements, W, R, Glyphs)
     || X <- lists:seq(0, ImageWidth - 1)].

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
