-module(qr_decor).

%% The decorator of a QR symbol: it takes the picture `qrcode' answers with
%% and paints it again, prettier.  The symbology is not touched — every
%% module keeps its place and its meaning, and a reader that reads the
%% plain symbol reads this one too, as long as the decoration leaves the
%% modules it is made of distinguishable.  What comes out is a picture of
%% the symbol, three 8-bit samples per pixel, which `png:rgb_to_png/3'
%% writes into a file.
%%
%% The decoration is made of:
%% the shape of a module        - a square, a disc, a squircle, or the
%%                                tracks the row of modules makes when each
%%                                of its ends is rounded
%% the gap between the modules  - the modules shrink, the background shows
%%                                between them; the tracks do not shrink
%% the eyes of the symbol       - the three finder patterns of 7.3.2 drawn
%%                                as a rounded ring with a rounded pupil,
%%                                as the decorative codes in the wild draw
%%                                them
%% the colors                   - the background and the foreground
%% the logo                     - a place of modules left free over the
%%                                middle of the symbol, for an image the
%%                                caller lays in afterwards
%%
%% What the decoration must not do is destroy the symbol.  The quiet zone
%% the coder put around the symbol stays the color of the background, the
%% eyes keep the ratio of their modules along the row through their middle,
%% and the place left for a logo covers the middle, where the recovery
%% coding of the level asked for is what brings the modules back.

-export([paint/2]).

-export_type([symbol/0]).

-type color() :: {0..255, 0..255, 0..255}.

%% A symbol as `qrcode' answers with it: the size in modules, the bitmap of
%% them, and the map of what the coder settled on.  That map is what tells
%% the painter the version and the level of the symbol, and so how much of
%% it the recovery coding can bring back.
-type symbol() :: #{width => pos_integer(),
                    height => pos_integer(),
                    bitmap => bitstring(),
                    info => map()}.

%% The modules of the symbol, as the painter sees them: the size in modules
%% and the rows of them, a dark module a one.
-type grid() :: {pos_integer(), pos_integer(), tuple()}.


%% The picture of a symbol as `qrcode' answers with it — the width and the
%% height in modules and the bitmap of them, one bit per module — and the
%% settings below.  The answer is the width and the height of the picture
%% in pixels and its samples: three bytes per pixel, the rows in order.
-spec paint(symbol(), map()) -> {pos_integer(), pos_integer(), binary()}.
paint(#{width := Width, height := Height, bitmap := Bitmap, info := _Info}, Options) ->
    O = parse_options(Options),
    Scale = maps:get(scale, O),
    Grid = grid(Width, Height, Bitmap),
    Eyes = eyes(Grid),
    Logo = logo(Grid, O, Scale),
    ImageWidth = Width * Scale,
    ImageHeight = Height * Scale,
    Paint = #{grid => Grid, scale => Scale, eyes => Eyes, logo => Logo,
              o => O, width => ImageWidth, height => ImageHeight},
    Rows = [paint_row(Y, Paint) || Y <- lists:seq(0, ImageHeight - 1)],
    {ImageWidth, ImageHeight, iolist_to_binary(Rows)};
paint(Symbol, _Options) ->
    error({invalid_symbol, Symbol}).


-spec options() -> map().
options() ->
    #{scale => 8,                    % pixels per module
      shape => square,               % square | circle | rounded | squircle
      gap => 0.0,                    % of a module, left free around it
      eye => square,                 % square | rounded | circle
      antialias => true,
      background => {255, 255, 255},
      foreground => {0, 0, 0},
      logo_modules => undefined}.    % modules to leave free for a logo


%%% ===================================================================
%%% The settings
%%% ===================================================================

-spec parse_options(map()) -> map().
parse_options(Options) when is_map(Options) ->
    maps:fold(fun check_option/3, options(), Options);
parse_options(Options) ->
    error({invalid_options, Options}).

-spec check_option(atom(), term(), map()) -> map().
check_option(scale, Value, Acc) when is_integer(Value), Value >= 1, Value =< 64 ->
    Acc#{scale => Value};
check_option(shape, Value, Acc)
  when Value =:= square; Value =:= circle; Value =:= rounded; Value =:= squircle ->
    Acc#{shape => Value};
check_option(gap, Value, Acc) when is_number(Value), Value >= 0, Value < 0.5 ->
    Acc#{gap => Value * 1.0};
check_option(eye, Value, Acc)
  when Value =:= square; Value =:= rounded; Value =:= circle ->
    Acc#{eye => Value};
check_option(antialias, Value, Acc) when Value =:= true; Value =:= false ->
    Acc#{antialias => Value};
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
check_option(logo_modules, Value, Acc) when is_integer(Value), Value >= 1 ->
    Acc#{logo_modules => Value};
check_option(logo_modules, {Width, Height}, Acc)
  when is_integer(Width), Width >= 1, is_integer(Height), Height >= 1 ->
    Acc#{logo_modules => {Width, Height}};
check_option(Name, Value, _Acc) ->
    error({invalid_option, Name, Value}).

-spec is_color(term()) -> boolean().
is_color({R, G, B}) when is_integer(R), R >= 0, R =< 255,
                         is_integer(G), G >= 0, G =< 255,
                         is_integer(B), B >= 0, B =< 255 ->
    true;
is_color(_) ->
    false.

%%% ===================================================================
%%% The modules of the symbol
%%% ===================================================================

-spec grid(pos_integer(), pos_integer(), bitstring()) -> grid().
grid(Width, Height, Bits) ->
    Rows = list_to_tuple([list_to_tuple([M || <<M:1>> <= Row])
                          || <<Row:Width/bits>> <= Bits]),
    {Width, Height, Rows}.

-spec module_at(grid(), non_neg_integer(), non_neg_integer()) -> 0 | 1.
module_at({_Width, _Height, Rows}, X, Y) ->
    element(X + 1, element(Y + 1, Rows)).


%%% ===================================================================
%%% The eyes of the symbol
%%% ===================================================================

%% The three finder patterns of 7.3.2, as the boxes of seven by seven
%% modules where they sit, or an empty list when they are to be painted as
%% plain modules.  The boxes are found, not assumed: a box is an eye when
%% its border is dark all the way round, the ring inside it is light, and
%% the middle of three by three is dark again — the figure no other place
%% of a QR symbol makes.
-spec eyes(grid()) -> [{non_neg_integer(), non_neg_integer()}].
eyes({Width, Height, _}) when Width < 7; Height < 7 ->
    [];
eyes(Grid) ->
    {MinX, MinY, MaxX, MaxY} = dark_box(Grid),
    Candidates = [{MinX, MinY}, {MaxX - 6, MinY}, {MinX, MaxY - 6}],
    [{X, Y} || {X, Y} <- Candidates, is_finder(Grid, X, Y)].

-spec dark_box(grid()) -> {non_neg_integer(), non_neg_integer(),
                           non_neg_integer(), non_neg_integer()}.
dark_box({Width, Height, _} = Grid) ->
    lists:foldl(fun(Y, Acc) ->
                        lists:foldl(fun(X, {MinX, MinY, MaxX, MaxY}) ->
                                            case module_at(Grid, X, Y) of
                                                1 ->
                                                    {min(MinX, X), min(MinY, Y),
                                                     max(MaxX, X), max(MaxY, Y)};
                                                0 ->
                                                    {MinX, MinY, MaxX, MaxY}
                                            end
                                    end, Acc, lists:seq(0, Width - 1))
                end, {Width, Height, -1, -1}, lists:seq(0, Height - 1)).

-spec is_finder(grid(), non_neg_integer(), non_neg_integer()) -> boolean().
is_finder(Grid, X, Y) ->
    X >= 0 andalso Y >= 0
        andalso fits(Grid, X, Y)
        andalso all(Grid, X, Y, border(0, 6), 1)
        andalso all(Grid, X, Y, border(1, 5), 0)
        andalso all(Grid, X, Y, border(2, 4), 1).

-spec fits(grid(), non_neg_integer(), non_neg_integer()) -> boolean().
fits({Width, Height, _}, X, Y) ->
    X + 6 < Width andalso Y + 6 < Height.

-spec all(grid(), non_neg_integer(), non_neg_integer(),
          [{non_neg_integer(), non_neg_integer()}], 0 | 1) -> boolean().
all(Grid, X, Y, Places, Value) ->
    lists:all(fun({DX, DY}) -> module_at(Grid, X + DX, Y + DY) =:= Value end, Places).

%% The modules of the border of a square, in the coordinates of that square.
-spec border(non_neg_integer(), non_neg_integer()) -> [{non_neg_integer(), non_neg_integer()}].
border(From, To) ->
    [{X, Y} || X <- lists:seq(From, To), Y <- lists:seq(From, To),
               X =:= From orelse X =:= To orelse Y =:= From orelse Y =:= To].

-spec eye_box_of(non_neg_integer(), non_neg_integer(),
                 [{non_neg_integer(), non_neg_integer()}]) ->
        {non_neg_integer(), non_neg_integer()} | none.
eye_box_of(X, Y, Boxes) ->
    case [{BX, BY} || {BX, BY} <- Boxes, X >= BX, X =< BX + 6, Y >= BY, Y =< BY + 6] of
        [Box | _] -> Box;
        [] -> none
    end.


%%% ===================================================================
%%% The logo over the middle of the symbol
%%% ===================================================================

%% Where the logo goes, in the pixels of the picture, or `undefined' when
%% no logo was asked for.  The box of the logo is measured in modules and
%% stands on the grid of the symbol: the modules it covers are switched off
%% whole, so that no edge of a logo ever cuts a module in two.  The ring of
%% The margin the caller leaves around the image is part of that box too:
%% box: the place and its margin together are what the symbol has to do
%% without.  The painter only leaves the place empty — laying the image
%% into it is not its trade, since that needs a resampler, and a resampler
%% belongs to whoever draws the image.
-spec logo(grid(), map(), pos_integer()) -> undefined | map().
logo(_Grid, #{logo_modules := undefined}, _Scale) ->
    undefined;
logo({Width, Height, _}, O, _Scale) ->
    {BoxWidth, BoxHeight} = logo_box(O),
    CornerX = (Width - BoxWidth) div 2,
    CornerY = (Height - BoxHeight) div 2,
    #{x0 => CornerX, y0 => CornerY,
      x1 => CornerX + BoxWidth, y1 => CornerY + BoxHeight}.

%% The box of the logo in modules, as the caller named it: a number for a
%% square box, or the two sides of a rectangular one.  There is no default
%% and no guess here — how much of the symbol a logo may take is a decision
%% about the message, not about the picture.  The coder reports `recovery',
%% the number of modules its version and level bring back, and that is the
%% number the decision weighs.
-spec logo_box(map()) -> {pos_integer(), pos_integer()}.
logo_box(#{logo_modules := N}) when is_integer(N) ->
    {N, N};
logo_box(#{logo_modules := {NWidth, NHeight}}) ->
    {NWidth, NHeight}.


%%% ===================================================================
%%% The painting
%%% ===================================================================

-spec paint_row(non_neg_integer(), map()) -> binary().
paint_row(Y, Paint) ->
    #{width := ImageWidth} = Paint,
    iolist_to_binary([pixel(X, Y, Paint) || X <- lists:seq(0, ImageWidth - 1)]).

-spec pixel(non_neg_integer(), non_neg_integer(), map()) -> binary().
pixel(X, Y, Paint) ->
    #{scale := Scale, o := O} = Paint,
    ModuleX = X div Scale,
    ModuleY = Y div Scale,
    Background = maps:get(background, O),
    case in_clear_zone(ModuleX, ModuleY, Paint) of
        true ->
            color_bytes(Background);
        false ->
            Cover = cover(X, Y, ModuleX, ModuleY, Paint),
            blend(Background, maps:get(foreground, O), Cover)
    end.

%% Whether the module stands in the place left for the logo, its image and
%% the margin around it together: such a module is switched off whole, since
%% the logo covers it wholly or cuts it, and a module cut by a logo is a
%% module a reader may read wrong.
-spec in_clear_zone(non_neg_integer(), non_neg_integer(), map()) -> boolean().
in_clear_zone(_ModuleX, _ModuleY, #{logo := undefined}) ->
    false;
in_clear_zone(ModuleX, ModuleY, #{logo := #{x0 := X0, y0 := Y0,
                                            x1 := X1, y1 := Y1}}) ->
    ModuleX >= X0 andalso ModuleX < X1 andalso ModuleY >= Y0 andalso ModuleY < Y1.

%% How much of the pixel the symbol covers, between 0.0 and 1.0.
-spec cover(non_neg_integer(), non_neg_integer(), non_neg_integer(), non_neg_integer(), map()) ->
        float().
cover(X, Y, ModuleX, ModuleY, Paint) ->
    #{grid := Grid, scale := Scale, eyes := Eyes, o := O} = Paint,
    U = (X rem Scale) * 1.0 / Scale,
    V = (Y rem Scale) * 1.0 / Scale,
    case eye_box_of(ModuleX, ModuleY, Eyes) of
        none ->
            #{shape := Shape, gap := Gap} = O,
            Bit = module_at(Grid, ModuleX, ModuleY),
            Fun = fun(UU, VV) -> module_shape(Shape, Bit, UU, VV, Gap, Grid, ModuleX, ModuleY) end,
            spread(Fun, U, V, Scale, O);
        {BX, BY} ->
            %% An eye is drawn by its own settings and as one
            %% figure, not as a mosaic of modules: the reader finds
            %% the symbol by these three figures, and they have to
            %% stay whole whatever the modules around them are made
            %% of.
            #{eye := Shape} = O,
            Fun = fun(UU, VV) -> eye_shape(Shape, UU, VV) end,
            spread(Fun, (X - BX * Scale) * 1.0 / Scale,
                      (Y - BY * Scale) * 1.0 / Scale, Scale, O)
    end.

%% The value of a shape over one pixel: its middle when the edges are left
%% hard, the mean of the middles of nine sub-pixels when they are not.
-spec spread(fun((float(), float()) -> 0 | 1), float(), float(), pos_integer(), map()) -> float().
spread(Fun, U, V, Scale, #{antialias := true}) when Scale >= 3 ->
    %% The pixel covers the piece [U, U + 1/Scale) of the module; the
    %% middles of the nine sub-pieces of it say how much of the pixel the
    %% shape takes.
    Step = 1.0 / (Scale * 3),
    Total = lists:sum([Fun(U + (I + 0.5) * Step, V + (J + 0.5) * Step)
                       || I <- lists:seq(0, 2), J <- lists:seq(0, 2)]),
    Total / 9.0;
spread(Fun, U, V, _Scale, _O) ->
    Fun(U, V) * 1.0.

%% The shapes of a module, in the coordinates of that module: 0 at its left
%% edge, 1 at its right.  The square, the disc and the squircle cut their own
%% corners and do not care what stands next to them; `rounded` is the one
%% shape that asks the neighbors, and so it is drawn over the whole row of
%% modules at once, as tracks.
-spec module_shape(atom(), 0 | 1, float(), float(), float(), grid(),
                   non_neg_integer(), non_neg_integer()) -> 0 | 1.
module_shape(square, 1, U, V, Gap, _Grid, _X, _Y) ->
    b2i(U >= Gap andalso U =< 1.0 - Gap andalso V >= Gap andalso V =< 1.0 - Gap);
module_shape(circle, 1, U, V, Gap, _Grid, _X, _Y) ->
    Radius = 0.5 - Gap,
    b2i(sq(U - 0.5) + sq(V - 0.5) =< sq(Radius));
module_shape(squircle, 1, U, V, Gap, _Grid, _X, _Y) ->
    %% The squircle keeps its sides straight and rounds the corner by the
    %% fixed part of a module, 0.4 — deep enough that a module of four pixels
    %% to a side no longer has a corner of its own at all.  A gap eats the
    %% sides from both hands, so the cut is held below the half of what is
    %% left: a radius of the whole half-side would be a disc, not a squircle.
    Radius = min(0.4, 0.8 * (0.5 - Gap)),
    b2i(rounded(U, V, Gap, Gap, 1.0 - Gap, 1.0 - Gap, Radius));
module_shape(rounded, Bit, U, V, _Gap, Grid, X, Y) ->
    b2i(track(Bit, U, V, corners(Grid, X, Y)));
module_shape(_Shape, 0, _U, _V, _Gap, _Grid, _X, _Y) ->
    0.

%% The corners of a module which the tracks of `rounded` round, as the four
%% pairs of the coordinate of the corner with its kind.  A corner where the
%% module ends — the two modules next to it along the sides are light — is
%% rounded away, and a corner where the track bends around a light module,
%% the one at the diagonal being dark, is rounded from the other side
%% instead.  The two kinds are the same arc of 0.4 of a module, seen from the
%% dark side and from the light one, which is what makes the row read as
%% tracks with rounded ends and bends.
-spec corners(grid(), non_neg_integer(), non_neg_integer()) ->
        [{0 | 1, 0 | 1, convex | concave}].
corners(Grid, X, Y) ->
    lists:filtermap(fun({CX, CY}) ->
        {DX, DY} = {2 * CX - 1, 2 * CY - 1},
        case {module_near(Grid, X, Y), module_near(Grid, X + DX, Y),
              module_near(Grid, X, Y + DY), module_near(Grid, X + DX, Y + DY)} of
            {1, 0, 0, _} -> {true, {CX, CY, convex}};
            {0, 1, 1, 1} -> {true, {CX, CY, concave}};
            _ -> false
        end
    end, [{0, 0}, {1, 0}, {0, 1}, {1, 1}]).

%% The module at a place outside the picture is light, as the quiet zone
%% around it is.
-spec module_near(grid(), integer(), integer()) -> 0 | 1.
module_near({Width, Height, _Rows} = Grid, X, Y) when X >= 0, Y >= 0, X < Width, Y < Height ->
    module_at(Grid, X, Y);
module_near(_Grid, _X, _Y) ->
    0.

%% Whether a point of a module belongs to the track it stands in.  A dark
%% module is a whole square from which the rounded corners are cut; a light
%% one carries nothing but the fill of a bend, which belongs to it only where
%% the track of its two dark neighbors turns away.
-spec track(0 | 1, float(), float(), [{0 | 1, 0 | 1, convex | concave}]) -> boolean().
track(1, U, V, Corners) ->
    lists:all(fun({CX, CY, Kind}) -> corner(Kind, U, V, CX, CY) end, Corners);
track(0, U, V, Corners) ->
    lists:any(fun({CX, CY, Kind}) -> Kind =:= concave andalso corner(Kind, U, V, CX, CY) end,
              Corners).

%% The corner of a module at (CX, CY), over the part of the module which
%% reaches it: the square of 0.4 of a module by the corner, cut by the arc of
%% that radius.  Both kinds are the same arc, read from the two sides: the
%% end of a track loses what stands outside the arc, the bend of a track
%% takes what stands outside it and nothing else.  The arc of an end and the
%% arc of a bend are of one radius and of one center when a track turns, so
%% the track is one figure with no seam in it.
-spec corner(convex | concave, float(), float(), 0 | 1, 0 | 1) -> boolean().
corner(convex, U, V, CX, CY) ->
    not outside_arc(U, V, CX, CY);
corner(concave, U, V, CX, CY) ->
    outside_arc(U, V, CX, CY).

%% Whether a point of a module stands in the corner of it and beyond the arc
%% which rounds that corner away.
-spec outside_arc(float(), float(), 0 | 1, 0 | 1) -> boolean().
outside_arc(U, V, CX, CY) ->
    {AX, AY} = {track_edge(CX), track_edge(CY)},
    ((CX =:= 0 andalso U =< AX) orelse (CX =:= 1 andalso U >= AX)) andalso
    ((CY =:= 0 andalso V =< AY) orelse (CY =:= 1 andalso V >= AY)) andalso
    sq(U - AX) + sq(V - AY) > sq(track_radius()).

%% The radius of the corner of a track, and the coordinate of the middle of
%% its arc counted from the corner of the module.
-spec track_radius() -> float().
track_radius() -> 0.4.

-spec track_edge(0 | 1) -> float().
track_edge(0) -> track_radius();
track_edge(1) -> 1.0 - track_radius().

%% The shapes of an eye, in the coordinates of its box of seven by seven
%% modules: the outer figure, the inner one cut out of it, the pupil put
%% back in the middle.
%% The ring of the finder pattern is what the reader measures, so it keeps
%% the whole box of seven by seven and is not thinned by the settings of a
%% module.
%% The rounding of the two outer figures is held below a module and a half:
%% the ring of the finder is what the reader measures to find the symbol, and
%% its corner modules have to stay dark.  A rounding of two and a half modules
%% — the deep one the decorative codes in the wild carry — cuts the corner of
%% the box down to a sixth of its area, and a Micro QR symbol, which is found
%% by its single finder, then goes undetected.  At 1.2 of a module the corner
%% keeps three quarters of its area, the ring still reads as a rounded one,
%% and the reader finds the symbol of either symbology.
-spec eye_shape(atom(), float(), float()) -> 0 | 1.
eye_shape(Shape, U, V) ->
    Outer = figure(Shape, U, V, 0.0, 0.0, 7.0, 7.0, 1.2),
    Inner = figure(Shape, U, V, 1.0, 1.0, 6.0, 6.0, 0.2),
    Pupil = figure(Shape, U, V, 2.0, 2.0, 5.0, 5.0, 0.5),
    b2i((Outer andalso not Inner) orelse Pupil).

-spec figure(atom(), float(), float(), float(), float(), float(), float(), float()) -> boolean().
figure(circle, U, V, X0, Y0, X1, Y1, _Radius) ->
    CenterX = (X0 + X1) / 2.0,
    CenterY = (Y0 + Y1) / 2.0,
    Half = (X1 - X0) / 2.0,
    sq(U - CenterX) + sq(V - CenterY) =< sq(Half);
figure(square, U, V, X0, Y0, X1, Y1, _Radius) ->
    %% The far edge belongs to the next figure: the boxes of an eye share
    %% their edges, and a closed interval would paint the same edge twice.
    U >= X0 andalso U < X1 andalso V >= Y0 andalso V < Y1;
figure(Shape, U, V, X0, Y0, X1, Y1, Radius) when Shape =:= rounded ->
    rounded(U, V, X0, Y0, X1, Y1, max(Radius, 0.001)).

-spec rounded(float(), float(), float(), float(), float(), float(), float()) -> boolean().
rounded(U, V, X0, Y0, X1, Y1, Radius) ->
    CenterX = min(max(U, X0 + Radius), X1 - Radius),
    CenterY = min(max(V, Y0 + Radius), Y1 - Radius),
    sq(U - CenterX) + sq(V - CenterY) =< sq(Radius).


%%% ===================================================================
%%% The colors
%%% ===================================================================

%% The foreground over the background, the part of the pixel it covers.
-spec blend(color(), color(), float()) -> binary().
blend({R0, G0, B0}, {R1, G1, B1}, T) ->
    <<(mix(R0, R1, T)), (mix(G0, G1, T)), (mix(B0, B1, T))>>.

%% The three samples of one color, as they stand.
-spec color_bytes(color()) -> binary().
color_bytes({R, G, B}) ->
    <<R, G, B>>.

-spec mix(0..255, 0..255, float()) -> 0..255.
mix(A, B, T) ->
    round(A + (B - A) * T).

-spec b2i(boolean()) -> 0 | 1.
b2i(true) -> 1;
b2i(false) -> 0.

-spec sq(number()) -> number().
sq(X) -> X * X.

