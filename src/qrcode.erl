-module(qrcode).

% The generator of QR code symbologies
% Based on "ГОСТ Р ИСО/МЭК 18004-2015 (ISO/IEC 18004:2015)"

% The implementation is very basic:
% Micro QR codes  - no
% Byte mode  - yes
% Digits mode  - yes
% Alpha-Digits mode  - yes
% Kanji mode  - no
% Mixed mode  - yes, the data is a list of mode tagged segments
% Extended channel interpretations (ECI) - yes
% Structured append mode  - yes
% FNC1  - yes, both positions: the GS1 format (first) and the AIM
%         application specifications (second); a formatted message comes in
%         as a blob whose GS characters divide the elements, and the coder
%         folds the separators into the data itself as the percent of the
%         alphanumeric mode or the GS byte of the byte mode (7.4.8.2)

-export([
         encode/1,
         encode/2
        ]).

%% The stages below are exported for the test suite only, which checks every
%% one of them against the standard on its own.  They are not part of the API
%% of the coder and stay hidden in a normal build.
-ifdef(TEST).
-export([
         analyze_data/3,
         make_parts/2,
         parse_options/1,
         plan_to_bits/3,
         pad_to_capacity/2,
         mask_and_overlay/6,
         rule3_runs/2
        ]).
-endif.

-export_type([symbol/0]).


% Recovery level
% l ~ 7%
% m ~ 15%
% q ~ 25%
% h ~ 30%
-type ecc_level() :: l | m | q | h.

-type version() :: 1..40.
-type ecc_spec() :: [{BlocksNum :: pos_integer(), TotalSize :: pos_integer(), DataSize :: pos_integer()}].

%% Mode indicators of 7.4.1, Table 2.  Kanji is not implemented yet, but the
%% mode is named here so the segment type does not change when it is added.
-type mode() :: numeric | alphanumeric | byte.

%% An interpretation number of 7.4.2: the AIM registry value of the character
%% set (or other interpretation) of the byte values that follow.  3 is the
%% interpretation of QR by default, ISO/IEC 8859-1, and needs no header.
-type eci() :: 0..16777215.

%% The application indicator of 7.4.8.3: a letter of the Latin alphabet, coded
%% as its ASCII value plus 100, or a two-digit number, coded as its value.
-type aim_indicator() :: char() | 0..99.

%% A piece of the message: data with the mode it has to be encoded in — the
%% byte mode may name the interpretation of its bytes, and a mode of its own
%% is none of the others.  `auto' asks the encoder to choose the mode,
%% possibly switching it inside the piece.  A GS1 or AIM message is given as
%% the blob the settings name a format for: its fields, divided by the GS
%% character, become `auto' pieces with a separator between them, so the
%% separator is the work of the coder (7.4.8.2), not a piece of the request.
-type request() :: {mode() | auto, binary()}
                 | {byte, eci(), binary()}.

%% A piece of the data stream once its mode is settled: the data with its
%% mode and its interpretation, or the separator of a formatted message not
%% yet folded into data.  The separator is internal to the coder — a blob
%% hands it over as the GS character that divides the fields — and it costs
%% no character of its own, but the data it becomes is data, so everything
%% that counts bits or cuts the stream walks over the folded plan and sees
%% only segments.
-type item() :: {mode(), eci(), binary()} | fnc1.

%% A segment of the folded plan: data with its mode and interpretation.
-type segment() :: {mode(), eci(), binary()}.

%% The character count indicator width in bits for every mode of a version
%% group of 7.4.1, Table 3.
%% The width of the character count indicator of a mode, zero for a mode
%% indicator that carries no characters at all.
%% The payload seen through one version's tables: its folded plan of segments,
%% the widths of the character count indicators they were planned against, and
%% the bits the settings reserve in front of the data of a symbol.
-type planned() :: {[segment()], cci_widths(), non_neg_integer()}.

-type cci_widths() :: #{mode() => non_neg_integer()}.

-type analysis_info() :: #{version => version(),
                           ecc_level => ecc_level(),
                           max_bits => pos_integer(),
                           ecc_spec => ecc_spec(),
                           plan => [segment()],
                           bits => pos_integer()}.

%% The keys are optional: the encoder fills in what the caller left out, and
%% `undefined' is exactly that — a value still to be chosen.
%% A module of the matrix while it is being built: either a module value or a
%% marker of the pattern that owns it — f finder, t timing, a alignment,
%% m format information, v version information, d data (7.7.2, 7.9, 7.10).
%% A symbol as the coder reports it: the size in modules and the bitmap of
%% the modules, dark being 1, and the map of what the coder settled on for
%% this message — its version, level and mask, the sizes of the symbol, and
%% how much of it the recovery coding is able to bring back.
-type symbol() :: #{width => pos_integer(),
                    height => pos_integer(),
                    bitmap => bitstring(),
                    info => symbol_info()}.

%% What the coder chose, and what the symbol can afford to lose.  `recovery'
%% is the number of modules the error correction of this version and level
%% restores, and it is the budget a logo or any other damage lives within.
-type symbol_info() :: #{version => version(),
                         ecc_level => ecc_level(),
                         mask => 0..7,
                         size => pos_integer(),          % with the quiet zone
                         modules => pos_integer(),       % without it
                         quiet_zone => non_neg_integer(),
                         ecc_spec => ecc_spec(),
                         recovery => non_neg_integer()}.

%% The data of one symbol: the segments of its part, the structured append
%% header that names the part (empty when the message is one symbol), and
%% the capacity of the version the part is encoded into.
-type part() :: #{version => version(),
                  ecc_level => ecc_level(),
                  max_bits => pos_integer(),
                  data_bits => pos_integer(),
                  ecc_spec => ecc_spec(),
                  plan => [segment()],
                  header => bitstring()}.

-type matrix_cell() :: 0 | 1 | f | t | a | m | v | d.
-type matrix() :: [[matrix_cell()]].

-type options() :: #{
                     ecc_level => ecc_level() | undefined,     % Default - h, see resolve/2
                     version => version() | undefined,         % Default - the smallest fitting one
                     quiet_zone => non_neg_integer(),     % Default - 4
                     structured => boolean(),                  % Default - false
                     format => none | gs1 | {aim, aim_indicator()}, % Default - none
                     eci => eci()                              % Default - 3, ISO/IEC 8859-1
                    }.


-define(CAPACITY,
        [
         %{Version, RecLevel}, {MaxDataBits, ECCBlocks=[{BlocksNum, BlockTotalSize, BlockDataSize}]}
         {{ 1, l}, {  152, [{1, 26, 19}]}},
         {{ 1, m}, {  128, [{1, 26, 16}]}},
         {{ 1, q}, {  104, [{1, 26, 13}]}},
         {{ 1, h}, {   72, [{1, 26,  9}]}},
         {{ 2, l}, {  272, [{1, 44, 34}]}},
         {{ 2, m}, {  224, [{1, 44, 28}]}},
         {{ 2, q}, {  176, [{1, 44, 22}]}},
         {{ 2, h}, {  128, [{1, 44, 16}]}},
         {{ 3, l}, {  440, [{1, 70, 55}]}},
         {{ 3, m}, {  352, [{1, 70, 44}]}},
         {{ 3, q}, {  272, [{2, 35, 17}]}},
         {{ 3, h}, {  208, [{2, 35, 13}]}},
         {{ 4, l}, {  640, [{1, 100, 80}]}},
         {{ 4, m}, {  512, [{2, 50, 32}]}},
         {{ 4, q}, {  384, [{2, 50, 24}]}},
         {{ 4, h}, {  288, [{4, 25,  9}]}},
         {{ 5, l}, {  864, [{1, 134, 108}]}},
         {{ 5, m}, {  688, [{2, 67, 43}]}},
         {{ 5, q}, {  496, [{2, 33, 15}, {2, 34, 16}]}},
         {{ 5, h}, {  368, [{2, 33, 11}, {2, 34, 12}]}},
         {{ 6, l}, { 1088, [{2, 86, 68}]}},
         {{ 6, m}, {  864, [{4, 43, 27}]}},
         {{ 6, q}, {  608, [{4, 43, 19}]}},
         {{ 6, h}, {  480, [{4, 43, 15}]}},
         {{ 7, l}, { 1248, [{2, 98, 78}]}},
         {{ 7, m}, {  992, [{4, 49, 31}]}},
         {{ 7, q}, {  704, [{2, 32, 14}, {4, 33, 15}]}},
         {{ 7, h}, {  528, [{4, 39, 13}, {1, 40, 14}]}},
         {{ 8, l}, { 1552, [{2, 121, 97}]}},
         {{ 8, m}, { 1232, [{2, 60, 38}, {2, 61, 39}]}},
         {{ 8, q}, {  880, [{4, 40, 18}, {2, 41, 19}]}},
         {{ 8, h}, {  688, [{4, 40, 14}, {2, 41, 15}]}},
         {{ 9, l}, { 1856, [{2, 146, 116}]}},
         {{ 9, m}, { 1456, [{3, 58, 36}, {2, 59, 37}]}},
         {{ 9, q}, { 1056, [{4, 36, 16}, {4, 37, 17}]}},
         {{ 9, h}, {  800, [{4, 36, 12}, {4, 37, 13}]}},
         {{10, l}, { 2192, [{2, 86, 68}, {2, 87, 69}]}},
         {{10, m}, { 1728, [{4, 69, 43}, {1, 70, 44}]}},
         {{10, q}, { 1232, [{6, 43, 19}, {2, 44, 20}]}},
         {{10, h}, {  976, [{6, 43, 15}, {2, 44, 16}]}},

         {{11, l}, { 2592, [{4, 101, 81}]}},
         {{11, m}, { 2032, [{1, 80, 50}, {4, 81, 51}]}},
         {{11, q}, { 1440, [{4, 50, 22}, {4, 51, 23}]}},
         {{11, h}, { 1120, [{3, 36, 12}, {8, 37, 13}]}},
         {{12, l}, { 2960, [{2, 116, 92}, {2, 117, 93}]}},
         {{12, m}, { 2320, [{6, 58, 36}, {2, 59, 37}]}},
         {{12, q}, { 1648, [{4, 46, 20}, {6, 47, 21}]}},
         {{12, h}, { 1264, [{7, 42, 14}, {4, 43, 15}]}},
         {{13, l}, { 3424, [{4, 133, 107}]}},
         {{13, m}, { 2672, [{8, 59, 37}, {1, 60, 38}]}},
         {{13, q}, { 1952, [{8, 44, 20}, {4, 45, 21}]}},
         {{13, h}, { 1440, [{12, 33, 11}, {4, 34, 12}]}},
         {{14, l}, { 3688, [{3, 145, 115}, {1, 146, 116}]}},
         {{14, m}, { 2920, [{4, 64, 40}, {5, 65, 41}]}},
         {{14, q}, { 2088, [{11, 36, 16}, {5, 37, 17}]}},
         {{14, h}, { 1576, [{11, 36, 12}, {5, 37, 13}]}},
         {{15, l}, { 4184, [{5, 109, 87}, {1, 110, 88}]}},
         {{15, m}, { 3320, [{5, 65, 41}, {5, 66, 42}]}},
         {{15, q}, { 2360, [{5, 54, 24}, {7, 55, 25}]}},
         {{15, h}, { 1784, [{11, 36, 12}, {7, 37, 13}]}},
         {{16, l}, { 4712, [{5, 122, 98}, {1, 123, 99}]}},
         {{16, m}, { 3624, [{7, 73, 45}, {3, 74, 46}]}},
         {{16, q}, { 2600, [{15, 43, 19}, {2, 44, 20}]}},
         {{16, h}, { 2024, [{3, 45, 15}, {13, 46, 16}]}},
         {{17, l}, { 5176, [{1, 135, 107}, {5, 136, 108}]}},
         {{17, m}, { 4056, [{10, 74, 46}, {1, 75, 47}]}},
         {{17, q}, { 2936, [{1, 50, 22}, {15, 51, 23}]}},
         {{17, h}, { 2264, [{2, 42, 14}, {17, 43, 15}]}},
         {{18, l}, { 5768, [{5, 150, 120}, {1, 151, 121}]}},
         {{18, m}, { 4504, [{9, 69, 43}, {4, 70, 44}]}},
         {{18, q}, { 3176, [{17, 50, 22}, {1, 51, 23}]}},
         {{18, h}, { 2504, [{2, 42, 14}, {19, 43, 15}]}},
         {{19, l}, { 6360, [{3, 141, 113}, {4, 142, 114}]}},
         {{19, m}, { 5016, [{3, 70, 44}, {11, 71, 45}]}},
         {{19, q}, { 3560, [{17, 47, 21}, {4, 48, 22}]}},
         {{19, h}, { 2728, [{9, 39, 13}, {16, 40, 14}]}},
         {{20, l}, { 6888, [{3, 135, 107}, {5, 136, 108}]}},
         {{20, m}, { 5352, [{3, 67, 41}, {13, 68, 42}]}},
         {{20, q}, { 3880, [{15, 54, 24}, {5, 55, 25}]}},
         {{20, h}, { 3080, [{15, 43, 15}, {10, 44, 16}]}},
         {{21, l}, { 7456, [{4, 144, 116}, {4, 145, 117}]}},
         {{21, m}, { 5712, [{17, 68, 42}]}},
         {{21, q}, { 4096, [{17, 50, 22}, {6, 51, 23}]}},
         {{21, h}, { 3248, [{19, 46, 16}, {6, 47, 17}]}},
         {{22, l}, { 8048, [{2, 139, 111}, {7, 140, 112}]}},
         {{22, m}, { 6256, [{17, 74, 46}]}},
         {{22, q}, { 4544, [{7, 54, 24}, {16, 55, 25}]}},
         {{22, h}, { 3536, [{34, 37, 13}]}},
         {{23, l}, { 8752, [{4, 151, 121}, {5, 152, 122}]}},
         {{23, m}, { 6880, [{4, 75, 47}, {14, 76, 48}]}},
         {{23, q}, { 4912, [{11, 54, 24}, {14, 55, 25}]}},
         {{23, h}, { 3712, [{16, 45, 15}, {14, 46, 16}]}},
         {{24, l}, { 9392, [{6, 147, 117}, {4, 148, 118}]}},
         {{24, m}, { 7312, [{6, 73, 45}, {14, 74, 46}]}},
         {{24, q}, { 5312, [{11, 54, 24}, {16, 55, 25}]}},
         {{24, h}, { 4112, [{30, 46, 16}, {2, 47, 17}]}},
         {{25, l}, {10208, [{8, 132, 106}, {4, 133, 107}]}},
         {{25, m}, { 8000, [{8, 75, 47}, {13, 76, 48}]}},
         {{25, q}, { 5744, [{7, 54, 24}, {22, 55, 25}]}},
         {{25, h}, { 4304, [{22, 45, 15}, {13, 46, 16}]}},
         {{26, l}, {10960, [{10, 142, 114}, {2, 143, 115}]}},
         {{26, m}, { 8496, [{19, 74, 46}, {4, 75, 47}]}},
         {{26, q}, { 6032, [{28, 50, 22}, {6, 51, 23}]}},
         {{26, h}, { 4768, [{33, 46, 16}, {4, 47, 17}]}},
         {{27, l}, {11744, [{8, 152, 122}, {4, 153, 123}]}},
         {{27, m}, { 9024, [{22, 73, 45}, {3, 74, 46}]}},
         {{27, q}, { 6464, [{8, 53, 23}, {26, 54, 24}]}},
         {{27, h}, { 5024, [{12, 45, 15}, {28, 46, 16}]}},

         {{28, l}, {12248, [{3, 147, 117}, {10, 148, 118}]}},
         {{28, m}, { 9544, [{3, 73, 45}, {23, 74, 46}]}},
         {{28, q}, { 6968, [{4, 54, 24}, {31, 55, 25}]}},
         {{28, h}, { 5288, [{11, 45, 15}, {31, 46, 16}]}},
         {{29, l}, {13048, [{7, 146, 116}, {7, 147, 117}]}},
         {{29, m}, {10136, [{21, 73, 45}, {7, 74, 46}]}},
         {{29, q}, { 7288, [{1, 53, 23}, {37, 54, 24}]}},
         {{29, h}, { 5608, [{19, 45, 15}, {26, 46, 16}]}},
         {{30, l}, {13880, [{5, 145, 115}, {10, 146, 116}]}},
         {{30, m}, {10984, [{19, 75, 47}, {10, 76, 48}]}},
         {{30, q}, { 7880, [{15, 54, 24}, {25, 55, 25}]}},
         {{30, h}, { 5960, [{23, 45, 15}, {25, 46, 16}]}},
         {{31, l}, {14744, [{13, 145, 115}, {3, 146, 116}]}},
         {{31, m}, {11640, [{2, 74, 46}, {29, 75, 47}]}},
         {{31, q}, { 8264, [{42, 54, 24}, {1, 55, 25}]}},
         {{31, h}, { 6344, [{23, 45, 15}, {28, 46, 16}]}},
         {{32, l}, {15640, [{17, 145, 115}]}},
         {{32, m}, {12328, [{10, 74, 46}, {23, 75, 47}]}},
         {{32, q}, { 8920, [{10, 54, 24}, {35, 55, 25}]}},
         {{32, h}, { 6760, [{19, 45, 15}, {35, 46, 16}]}},
         {{33, l}, {16568, [{17, 145, 115}, {1, 146, 116}]}},
         {{33, m}, {13048, [{14, 74, 46}, {21, 75, 47}]}},
         {{33, q}, { 9368, [{29, 54, 24}, {19, 55, 25}]}},
         {{33, h}, { 7208, [{11, 45, 15}, {46, 46, 16}]}},
         {{34, l}, {17528, [{13, 145, 115}, {6, 146, 116}]}},
         {{34, m}, {13800, [{14, 74, 46}, {23, 75, 47}]}},
         {{34, q}, { 9848, [{44, 54, 24}, {7, 55, 25}]}},
         {{34, h}, { 7688, [{59, 46, 16}, {1, 47, 17}]}},
         {{35, l}, {18448, [{12, 151, 121}, {7, 152, 122}]}},
         {{35, m}, {14496, [{12, 75, 47}, {26, 76, 48}]}},
         {{35, q}, {10288, [{39, 54, 24}, {14, 55, 25}]}},
         {{35, h}, { 7888, [{22, 45, 15}, {41, 46, 16}]}},
         {{36, l}, {19472, [{6, 151, 121}, {14, 152, 122}]}},
         {{36, m}, {15312, [{6, 75, 47}, {34, 76, 48}]}},
         {{36, q}, {10832, [{46, 54, 24}, {10, 55, 25}]}},
         {{36, h}, { 8432, [{2, 45, 15}, {64, 46, 16}]}},
         {{37, l}, {20528, [{17, 152, 122}, {4, 153, 123}]}},
         {{37, m}, {15936, [{29, 74, 46}, {14, 75, 47}]}},
         {{37, q}, {11408, [{49, 54, 24}, {10, 55, 25}]}},
         {{37, h}, { 8768, [{24, 45, 15}, {46, 46, 16}]}},
         {{38, l}, {21616, [{4, 152, 122}, {18, 153, 123}]}},
         {{38, m}, {16816, [{13, 74, 46}, {32, 75, 47}]}},
         {{38, q}, {12016, [{48, 54, 24}, {14, 55, 25}]}},
         {{38, h}, { 9136, [{42, 45, 15}, {32, 46, 16}]}},
         {{39, l}, {22496, [{20, 147, 117}, {4, 148, 118}]}},
         {{39, m}, {17728, [{40, 75, 47}, {7, 76, 48}]}},
         {{39, q}, {12656, [{43, 54, 24}, {22, 55, 25}]}},
         {{39, h}, { 9776, [{10, 45, 15}, {67, 46, 16}]}},
         {{40, l}, {23648, [{19, 148, 118}, {6, 149, 119}]}},
         {{40, m}, {18672, [{18, 75, 47}, {31, 76, 48}]}},
         {{40, q}, {13328, [{34, 54, 24}, {34, 55, 25}]}},
         {{40, h}, {10208, [{20, 45, 15}, {61, 46, 16}]}}
        ]).


% Characters Count Indicator
% The character count indicator sizes of 7.4.1, Table 3
-define(CCI_SIZE,
        [
         % StartLevel, FinishLevel, Digit, AlphaNum, Byte, Kanji
         {1, 9, 10,  9,  8,  8},         % Version 1-9
         {10, 26, 12, 11, 16, 10},       % Version 10-26
         {27, 40, 14, 13, 16, 12}        % Version 27-40
        ]).

% Mode indicators of 7.4.1, Table 2
-define(MI_ECI,                   <<2#0111:4>>).
-define(MI_DIGIT,                 <<2#0001:4>>).
-define(MI_ALPHANUMERIC,          <<2#0010:4>>).
-define(MI_STRUCTURED_APPEND,     <<2#0011:4>>).
-define(MI_BYTE,                  <<2#0100:4>>).
-define(MI_KANJI,                 <<2#1000:4>>).
-define(MI_FNC1_FIRST_POSITION,   <<2#0101:4>>).
-define(MI_FNC1_SECOND_POSITION,  <<2#1001:4>>).
-define(MI_TERMINATOR,            <<2#0000:4>>).

%% The interpretation of QR by default (7.3.2): ISO/IEC 8859-1, ECI 3, the one
%% a byte segment is read in when no ECI header names another; the widest
%% designation of 7.4.2.2 is 24 bits; and the GS character a separator stands
%% for, the byte value it carries into the data and into the parity of a set.
-define(ECI_DEFAULT, 3).
-define(ECI_MAX, 16777215).
-define(GS, 16#1D).


%% The coordinates of the central module of the alignment patterns, version
%% by version: Annex E, Table E.1.
-define(ALIGNMENT_BLOCKS,
        [                                % Version
         [],                             %  1
         [6, 18],                        %  2
         [6, 22],                        %  3
         [6, 26],                        %  4
         [6, 30],                        %  5
         [6, 34],                        %  6
         [6, 22, 38],                    %  7
         [6, 24, 42],                    %  8
         [6, 26, 46],                    %  9
         [6, 28, 50],                    % 10
         [6, 30, 54],                    % 11
         [6, 32, 58],                    % 12
         [6, 34, 62],                    % 13
         [6, 26, 46, 66],                % 14
         [6, 26, 48, 70],                % 15
         [6, 26, 50, 74],                % 16
         [6, 30, 54, 78],                % 17
         [6, 30, 56, 82],                % 18
         [6, 30, 58, 86],                % 19
         [6, 34, 62, 90],                % 20
         [6, 28, 50, 72, 94],            % 21
         [6, 26, 50, 74, 98],            % 22
         [6, 30, 54, 78, 102],           % 23
         [6, 28, 54, 80, 106],           % 24
         [6, 32, 58, 84, 110],           % 25
         [6, 30, 58, 86, 114],           % 26
         [6, 34, 62, 90, 118],           % 27
         [6, 26, 50, 74, 98, 122],       % 28
         [6, 30, 54, 78, 102, 126],      % 29
         [6, 26, 52, 78, 104, 130],      % 30
         [6, 30, 56, 82, 108, 134],      % 31
         [6, 34, 60, 86, 112, 138],      % 32
         [6, 30, 58, 86, 114, 142],      % 33
         [6, 34, 62, 90, 118, 146],      % 34
         [6, 30, 54, 78, 102, 126, 150], % 35
         [6, 24, 50, 76, 102, 128, 154], % 36
         [6, 28, 54, 80, 106, 132, 158], % 37
         [6, 32, 58, 84, 110, 136, 162], % 38
         [6, 26, 54, 82, 110, 138, 166], % 39
         [6, 30, 58, 86, 114, 142, 170]  % 40
        ]).

% The remainder bits of Table 7, the capacity table of 7.4.10
-define(REMAINDER_BITS,
    [          %  Version 
        0,     %  1
        7,     %  2
        7,     %  3
        7,     %  4
        7,     %  5
        7,     %  6
        0,     %  7
        0,     %  8
        0,     %  9
        0,     % 10
        0,     % 11
        0,     % 12
        0,     % 13
        3,     % 14
        3,     % 15
        3,     % 16
        3,     % 17
        3,     % 18
        3,     % 19
        3,     % 20
        4,     % 21
        4,     % 22
        4,     % 23
        4,     % 24
        4,     % 25
        4,     % 26
        4,     % 27
        3,     % 28
        3,     % 29
        3,     % 30
        3,     % 31
        3,     % 32
        3,     % 33
        3,     % 34
        0,     % 35
        0,     % 36
        0,     % 37
        0,     % 38
        0,     % 39
        0      % 40
    ]).

-define(PAD_0, 2#11101100).
-define(PAD_1, 2#00010001).


-define(PENALTY_RULE_1, 3).
-define(PENALTY_RULE_2, 3).
-define(PENALTY_RULE_3, 40).
-define(PENALTY_RULE_4, 10).

%% The three finder patterns together with the separators that keep the
%% data away from them, in the order the rows of a symbol meet them: the
%% eight rows of the two top blocks, one byte of the left block and one of
%% the right per row, then the eight rows of the bottom left block.  A byte
%% is a row of a block, seven modules of the pattern plus its separator;
%% the separator row of a block is an empty byte.  The right block reads
%% mirrored, its separator being the first bit of its byte.  The bottom
%% left block stands alone in its rows, so it is written one byte per row,
%% and its seven rows of the pattern make the square.
-define(FINDER_BITS,
        <<2#11111110, 2#01111111,
          2#10000010, 2#01000001,
          2#10111010, 2#01011101,
          2#10111010, 2#01011101,
          2#10111010, 2#01011101,
          2#10000010, 2#01000001,
          2#11111110, 2#01111111,
          2#00000000, 2#00000000,
          2#00000000,
          2#11111110,
          2#10000010,
          2#10111010,
          2#10111010,
          2#10111010,
          2#10000010,
          2#11111110>>).

%% The structured append header of 8.1 and 8.2: the mode, the position of a
%% part, one less than the number of the parts and the parity byte.  It
%% carries no character count indicator, so its size is fixed.
-define(STRUCTURED_HEADER_BITS, 20).

%% Both fields of the sequence indicator are 4 bits.
-define(MAX_PARTS, 16).

-define(VERSION_INFO_POLY, 2#0001_1111_0010_0101).
-define(FORMAT_INFO_POLY,  2#0000_0101_0011_0111).
-define(FORMAT_INFO_MASK,  2#0101_0100_0001_0010).

% Max data in bytes: 6.1 e) 2), the byte mode of version 40-L
-define(MAX_BYTES_PER_CODE, 2953).


%% The symbols the message is carried by, in the order of the structured
%% append sequence.  A message that stays inside one symbol gives a list of
%% one, so the shape of the answer never depends on how the data was split.
%%
%% The message is given either as a plain blob, whose mode the encoder
%% chooses itself, or as the segments the caller has already given a mode.
%%
%% encode/1 is the same question with no settings at all: every one of them
%% takes its default.
-spec encode(binary() | [request()]) -> [symbol()] | no_return().
encode(DataOrRequests) ->
    encode(DataOrRequests, #{}).

-spec encode(binary(), options()) -> [symbol()] | no_return();
      ([request()], options()) -> [symbol()] | no_return().
encode(Data, Options) when is_binary(Data) ->
    Parsed = parse_options(Options),
    encode_parsed(blob_requests(Data, Parsed), Parsed);
encode(Requests, Options) when is_list(Requests) ->
    encode_parsed(Requests, parse_options(Options)).

encode_parsed(Requests, Parsed) ->
    Parts = make_parts(Requests, Parsed),         % 7.4, 8 the data of every symbol
    [symbol(Part, Parsed) || Part <- Parts].      % 7.5-7.10 the picture of one symbol

%% A plain blob as one request — or, in the formats that divide a message
%% into data elements, as the elements a reader hands back, divided by the GS
%% character: the decoded form of a GS1 or AIM message is its input form, and
%% a raw GS inside such data can only be a separator (7.4.8.2).  An empty
%% element is an error, never a silent field of no data.
blob_requests(Data, #{format := Format}) when Format =/= none ->
    Fields = binary:split(Data, <<?GS>>, [global]),
    case lists:member(<<>>, Fields) of
        true ->
            error({invalid_request, empty_gs1_field});
        false ->
            lists:join(fnc1, [{auto, F} || F <- Fields])
    end;
blob_requests(Data, _Options) ->
    [{auto, Data}].


%% The only place that reads the options.  A wrong or unknown key is an
%% error, never a silent default: an unnoticed typo in a key would produce a
%% symbol the caller did not ask for.
-spec parse_options(options()) -> options() | no_return().
parse_options(Options) ->
    maps:fold(fun(Key, Value, Acc) -> check_option(Key, Value, Acc) end,
              #{ecc_level => undefined, version => undefined,
                quiet_zone => 4, structured => false,
                format => none, eci => ?ECI_DEFAULT},
              Options).


check_option(ecc_level, Value, Acc) when Value =:= l; Value =:= m;
                                         Value =:= q; Value =:= h ->
    Acc#{ecc_level => Value};
check_option(version, Value, Acc) when is_integer(Value), Value >= 1, Value =< 40 ->
    Acc#{version => Value};
check_option(quiet_zone, Value, Acc) when is_integer(Value), Value >= 0 ->
    Acc#{quiet_zone => Value};
check_option(structured, Value, Acc) when Value =:= true; Value =:= false ->
    Acc#{structured => Value};
check_option(format, none, Acc) ->
    Acc#{format => none};
check_option(format, gs1, Acc) ->
    Acc#{format => gs1};
check_option(format, {aim, Indicator}, Acc) when is_integer(Indicator) ->
    case check_aim_indicator(Indicator) of
        true ->
            Acc#{format => {aim, Indicator}};
        false ->
            error({invalid_option, format, {aim, Indicator}})
    end;
check_option(eci, Value, Acc) when is_integer(Value), Value >= 0, Value =< ?ECI_MAX ->
    Acc#{eci => Value};
check_option(Key, Value, _Acc) ->
    error({invalid_option, Key, Value}).


%% The application indicator of 7.4.8.3: a letter of the Latin alphabet or a
%% two-digit number, and nothing else.
check_aim_indicator(Ch) when (Ch >= $a andalso Ch =< $z) orelse
                             (Ch >= $A andalso Ch =< $Z) ->
    true;
check_aim_indicator(Number) when is_integer(Number), Number >= 0, Number =< 99 ->
    true;
check_aim_indicator(_) ->
    false.


%% The parts the message is cut into.  A plain message takes the version and
%% the level the encoder settles on and stays one part; a structured one is
%% cut at the version the caller pinned, because only a pinned version says
%% how wide a part is.
-spec make_parts([request()], options()) -> [part()] | no_return().
make_parts(Requests, #{structured := false} = Options) ->
    Info = resolve(Requests, Options),
    Prefix = prefix(Options),
    [Info#{header => Prefix,
           data_bits => maps:get(max_bits, Info) - bit_size(Prefix)}];
make_parts(Requests, Options) ->
    structured_parts(Requests, Options).


%% The bits a symbol carries in front of its data because of the settings, as
%% the header of the part that owns them.  The mode of 7.4.8 names the format
%% of the whole message and stands once at the head of the data of every
%% symbol of the set, after the header of the set: the first position for GS1,
%% the second with its application indicator for an AIM specification.  The
%% two are one state of a symbol and cannot share it; where a separator of
%% data elements stands is said by the message itself, and the separator is
%% data of 7.4.8.2, not a header.  Like the header of a set, this marker is
%% not a segment of the message.
prefix(#{format := gs1}) ->
    ?MI_FNC1_FIRST_POSITION;
prefix(#{format := {aim, Indicator}}) ->
    <<?MI_FNC1_SECOND_POSITION/bitstring, (aim_indicator_byte(Indicator)):8>>;
prefix(_Options) ->
    <<>>.


%% The application indicator as the byte of 7.4.8.3: a letter by its ASCII
%% value plus 100, a number by its value.
aim_indicator_byte(Ch) when (Ch >= $a andalso Ch =< $z) orelse
                            (Ch >= $A andalso Ch =< $Z) ->
    Ch + 100;
aim_indicator_byte(Number) when is_integer(Number) ->
    Number.


%% Structured append of 8.1, 8.2 and 8.3: the message keeps one mode plan for all its
%% parts, is cut into pieces a part can carry, and every part declares the
%% same parity byte so that a reader can tell the parts of one message from
%% the parts of two.
-spec structured_parts([request()], options()) -> [part()] | no_return().
structured_parts(Requests, #{version := Version, ecc_level := Level} = Options)
  when Version =/= undefined ->
    Checked = check_requests(Requests, Options),
    Tried = [Parts || Try <- levels_to_try(Level),
                      Parts <- [parts_at_version(Checked, Version, Try, Options)],
                      Parts =/= undefined],
    case Tried of
        %% A set of one symbol is a set all the same: the caller asked for
        %% one, and 8.2 says nothing against it — its field counts the
        %% symbols of a set from one to sixteen, so a single part is a
        %% legal set and carries the header of one.
        [Parts|_] ->
            Parts;
        [] ->
            %% the message needs more symbols than the 4 bits of the
            %% sequence indicator can number
            error({too_much_data, Version, lists:last(levels_to_try(Level))})
    end;
structured_parts(_Requests, _Options) ->
    %% Without a pinned version the number of the parts would follow from the
    %% tables of the encoder instead of from what the caller asked for.
    error({invalid_option, version, undefined}).


%% The parts of one message at one version and level, or undefined when the
%% message does not fit into a set the standard can describe.
-spec parts_at_version([item()], version(), ecc_level(), options()) ->
    [part()] | undefined.
parts_at_version(Requests, Version, Level, Options) ->
    Prefix = prefix(Options),
    case lists:keyfind({Version, Level}, 1, ?CAPACITY) of
        {_, {MaxBits, EccSpec}} ->
            Cci = cci(Version),
            Items = plan_segments(Requests, Cci, maps:get(eci, Options)),
            %% The parity is the XOR of the message as it was given, the
            %% separator counting as the GS it stands for; the folded plan is
            %% the data the parts carry.
            Parity = parity_of(Items),
            Plan = fold_separators(Items, maps:get(format, Options) =/= none),
            Budget = MaxBits - ?STRUCTURED_HEADER_BITS - bit_size(Prefix),
            case split_plan(Plan, Cci, Budget) of
                {Split, []} when length(Split) =< ?MAX_PARTS ->
                    Total = length(Split),
                    [#{version => Version, ecc_level => Level,
                       max_bits => MaxBits, data_bits => Budget,
                       ecc_spec => EccSpec, plan => PlanOfPart,
                       header => <<(structured_header(Position, Total, Parity))/bitstring,
                                   Prefix/bitstring>>}
                     || {Position, PlanOfPart} <- lists:zip(lists:seq(0, Total - 1), Split)];
                %% a leftover means the message needs more parts than the
                %% 4 bits of the sequence indicator can number
                _ ->
                    undefined
            end;
        false ->
            undefined
    end.


%% The plan cut into what one part carries, greedy from the front, and what
%% no further part could take.  A segment that does not fit whole is cut at a
%% character boundary, the cut being invisible in the encoded data.
-spec split_plan([segment()], cci_widths(), pos_integer()) ->
    {[[segment()]], [segment()]}.
split_plan(Plan, Cci, Budget) -> split_plan(Plan, Cci, Budget, []).

split_plan(Plan, Cci, Budget, Acc) ->
    case take_part(Plan, Cci, Budget) of
        {[], _} -> {lists:reverse(Acc), Plan};
        {Part, Rest} -> split_plan(Rest, Cci, Budget, [Part|Acc])
    end.

%% The interpretation in effect travels with the walk: a part of a set is its
%% own data stream, so every part starts at the default interpretation, and a
%% byte segment under another one spends the bits of an ECI header with its
%% data.  The plan here is folded: separators have become data already, and
%% what is left to cut are segments only.
-spec take_part([segment()], cci_widths(), pos_integer()) ->
    {[segment()], [segment()]}.
take_part(Plan, Cci, Budget) ->
    take_part(Plan, Cci, Budget, [], ?ECI_DEFAULT, 0).

take_part([{Mode, Eci, Data}|Rest], Cci, Budget, Acc, Current, Used) ->
    Switch = bit_size(eci_switch(Mode, Eci, Current)),
    Overhead = Switch + 4 + maps:get(Mode, Cci),
    Free = Budget - Used - Overhead,
    %% The mode says how much fits into the bits left, the segment says how
    %% much there is to take at all.
    Chars = min(fit_chars(Mode, Free, Cci), byte_size(Data)),
    Current2 = next_eci(Mode, Eci, Current),
    case Chars of
        0 when Acc =:= [] -> {[], [{Mode, Eci, Data}|Rest]};
        0 -> {lists:reverse(Acc), [{Mode, Eci, Data}|Rest]};
        Chars ->
            Taken = binary:part(Data, 0, Chars),
            Left = binary:part(Data, Chars, byte_size(Data) - Chars),
            Payload = payload_bits(Mode, Chars),
            case Left of
                <<>> -> take_part(Rest, Cci, Budget,
                                  [{Mode, Eci, Taken}|Acc], Current2,
                                  Used + Overhead + Payload);
                %% A segment cut in two leaves its mode and character count in
                %% both pieces: the second half is a segment of its own now,
                %% at the head of the next part's stream, with its own ECI
                %% header to spend if it needs one.
                _ -> take_part([{Mode, Eci, Left}|Rest], Cci, Budget,
                               [{Mode, Eci, Taken}|Acc], Current2,
                               Used + Overhead + Payload)
            end
    end;
take_part([], _Cci, _Budget, Acc, _Current, _Used) ->
    {lists:reverse(Acc), []}.



%% How many characters of the mode still fit into the bits left: the whole
%% segment was charged for its overhead already, so only the packing of the
%% characters is counted here.
-spec fit_chars(mode(), integer(), cci_widths()) -> non_neg_integer().
fit_chars(Mode, Free, _Cci) when Free > 0 -> more_chars(Mode, Free, 0);
fit_chars(_Mode, _Free, _Cci) -> 0.

more_chars(Mode, Free, Chars) ->
    case payload_bits(Mode, Chars + 1) =< Free of
        true -> more_chars(Mode, Free, Chars + 1);
        false -> Chars
    end.


%% The parity byte of the header of a set: the XOR of the byte values of the
%% input data of the whole message, taken before that data was cut into the
%% 8.3 defines the byte as the XOR of the input data, taken before the data is
%% cut into the blocks of the set, with the mode indicators, the character count
%% indicators, the terminator and the pad characters named as standing outside.
%% So it is the message as it was handed over, not the codewords of a symbol:
%% the parts of one set may differ in version and in mode, and the byte has to
%% name the one message they all carry.  A separator counts as the GS byte it
%% stands for — the byte value it carries into the data whatever its carrier
%% is, 7.4.8.2 — and the doubling of a literal percent stands outside, the
%% input had one percent.
-spec parity_of([item()]) -> byte().
parity_of(Items) ->
    lists:foldl(fun(fnc1, Acc) -> Acc bxor ?GS;
                   ({_Mode, _Eci, Data}, Acc) -> xor_bytes(Acc, Data)
                end,
                0,
                Items).

xor_bytes(Acc, <<>>) -> Acc;
xor_bytes(Acc, <<Byte, Rest/binary>>) -> xor_bytes(Acc bxor Byte, Rest).


%% 8.2 and 8.3: the mode 0011, the position of the part, one less than the
%% number of the parts, and the parity byte.
-spec structured_header(0..15, 1..16, byte()) -> bitstring().
structured_header(Position, Total, Parity) ->
    <<2#0011:4, Position:4, (Total - 1):4, Parity:8>>.


%% One symbol: the header of its part, the segments of the part, the padding
%% and the error correction of its version, the matrix with its patterns and
%% the best of the masks.
-spec symbol(part(), options()) -> symbol().
symbol(Part, Options) ->
    #{version := Version, ecc_level := EccLevel, max_bits := MaxBits,
      ecc_spec := EccSpec} = Part,
    #{quiet_zone := QuietZoneSize} = Options,
    Bitstream = part_bits(Part),                          % 7.4.1-7.4.9
    Padded = pad_to_capacity(Bitstream, MaxBits),         % 7.4.10
    Blocks = generate_ecc_blocks(Padded, EccSpec),        % 7.5.2
    Codewords = merge_blocks(Blocks),                     % 7.6
    Matrix = place_modules(Version, Codewords),           % 7.7
    {MaskType, Masked} = apply_best_mask(Matrix, Version), % 7.8
    Bitmap = render(Masked, Version, EccLevel, MaskType, QuietZoneSize), % 7.9, 7.10
    Size = dim(Version) + 2 * QuietZoneSize,
    #{width => Size, height => Size, bitmap => Bitmap,
      info => #{version => Version, ecc_level => EccLevel, mask => MaskType,
                size => Size, modules => dim(Version), quiet_zone => QuietZoneSize,
                ecc_spec => EccSpec, recovery => recovery(EccSpec)}}.

%% How many modules the recovery coding of a version brings back.  Every
%% block of the version corrects up to half of its check codewords of
%% errors, an error is a codeword, and a codeword is eight modules: a logo
%% that covers fewer modules than this leaves the symbol readable.
-spec recovery(ecc_spec()) -> non_neg_integer().
recovery(Spec) ->
    lists:sum([Blocks * ((Total - Data) div 2) * 8
               || {Blocks, Total, Data} <- Spec]).


%% The bits of one part: the header that names the part of the set — empty
%% when the message is a single symbol — and the segments of its plan, each
%% with its mode indicator and character count.
-spec part_bits(part()) -> bitstring().
part_bits(#{header := Header, plan := Plan, version := Version,
            data_bits := DataBits}) ->
    <<(Header)/bitstring, (plan_to_bits(Plan, Version, DataBits))/bitstring>>.

%% A matrix of the symbol of the given version with the data codewords
%% embedded into it.
-spec place_modules(version(), binary()) -> matrix().
place_modules(Version, Codewords) ->
    Dim = dim(Version),
    embed_data(Dim, alignment_patterns(Version), get_remainder(Version), Codewords).


%% All eight masks are applied to the matrix, the static patterns are added
%% to every candidate and the candidate with the lowest penalty is chosen.
%% The mask and the patterns are laid down in one pass: the mask bit of a
%% data cell is computed where the cell is copied, so neither the grid of
%% the mask nor a masked copy of the matrix is ever built.
-spec apply_best_mask(matrix(), version()) -> {0..7, matrix()}.
apply_best_mask(Matrix, Version) ->
    Dim = dim(Version),
    AlignmentCoords = alignment_patterns(Version),
    F = finder_bits(),
    T = timing_bits(Dim, AlignmentCoords),
    A = alignment_bits(AlignmentCoords),
    Candidates = [element(4, mask_and_overlay(MaskType, Matrix, F, T, A, 0))
                  || MaskType <- lists:seq(0, 7)],
    choose_matrix(Candidates).


% One candidate: the rows run numbered, the columns are counted inside
% overlay_row, the three bitstreams feed the markers they own.
-spec mask_and_overlay(0..7, matrix(), bitstring(), bitstring(), bitstring(),
                       non_neg_integer()) ->
    {bitstring(), bitstring(), bitstring(), matrix()}.
mask_and_overlay(_MaskType, [], F, T, A, _Row) ->
    {F, T, A, []};
mask_and_overlay(MaskType, [H|L], F, T, A, Row) ->
    {F0, T0, A0, Cells} = overlay_row(MaskType, Row, 0, H, F, T, A, []),
    {F1, T1, A1, Grid} = mask_and_overlay(MaskType, L, F0, T0, A0, Row + 1),
    {F1, T1, A1, [Cells|Grid]}.

overlay_row(_MaskType, _Row, _Col, [], F, T, A, Acc) ->
    {F, T, A, lists:reverse(Acc)};
overlay_row(MaskType, Row, Col, [H|L], F, T, A, Acc) when is_integer(H) ->
    overlay_row(MaskType, Row, Col + 1, L, F, T, A, [H bxor mask(MaskType, Row, Col)|Acc]);
overlay_row(MaskType, Row, Col, [H|L], F, T, A, Acc) ->
    {H0, F0, T0, A0} = pattern_bit(H, F, T, A),
    overlay_row(MaskType, Row, Col + 1, L, F0, T0, A0, [H0|Acc]).

pattern_bit(f, <<B:1, F/bits>>, T, A) -> {B, F, T, A};
pattern_bit(t, F, <<B:1, T/bits>>, A) -> {B, F, T, A};
pattern_bit(a, F, T, <<B:1, A/bits>>) -> {B, F, T, A};
pattern_bit(H, F, T, A) -> {H, F, T, A}.


%% Format and version information are placed, the quiet zone is added and the
%% result is packed into a bitmap.
-spec render(matrix(), version(), ecc_level(), 0..7, non_neg_integer()) -> bitstring().
render(Matrix, Version, EccLevel, MaskType, QuietZoneSize) ->
    finalize(dim(Version), format_info_bits(EccLevel, MaskType),
             version_info_bits(Version), QuietZoneSize, Matrix).


%% The smallest version in which the payload fits at the requested level.
%% The groups of ?CCI_SIZE are ordered by version, so the first fitting
%% candidate is the version we want.
-spec analyze_data([request()], options(), ecc_level()) ->
    analysis_info() | no_return().
analyze_data(Requests, Options, EccLevel) ->
    Checked = check_requests(Requests, Options),
    case lists:flatmap(fun(Group) -> fitting_versions(Checked, Group, EccLevel, Options) end,
                       ?CCI_SIZE) of
        [AnalysisInfo|_] -> AnalysisInfo;
        [] -> error({too_much_data, EccLevel})
    end.


%% 7.1 and Table 1: how the version and the recovery level are settled.  A pinned
%% version is never raised, an unpinned recovery level is pushed to the best
%% one that still fits, and with nothing pinned the highest level `h' and the
%% smallest fitting version are used.
-spec resolve([request()], options()) -> analysis_info() | no_return().
resolve(Requests, Options) ->
    Checked = check_requests(Requests, Options),
    Level = maps:get(ecc_level, Options),
    case maps:get(version, Options) of
        undefined ->
            analyze_data(Checked, Options, resolve_level(Level));
        Version ->
            Levels = levels_to_try(Level),
            case [Info || Candidate <- Levels,
                          Info <- [fit_at_version(Checked, Version, Candidate, Options)],
                          Info =/= undefined] of
                [AnalysisInfo|_] -> AnalysisInfo;
                %% The payload does not fit even at the weakest level, so the
                %% name of that level is what the caller is told about.
                [] -> error({too_much_data, Version, lists:last(Levels)})
            end
    end.


%% The level to use when the caller did not name one.
resolve_level(undefined) -> h;
resolve_level(Level) -> Level.


%% The levels tried for a pinned version, the strongest recovery first, so
%% that an unnamed level becomes the best one the payload still fits into.
levels_to_try(undefined) -> [h, q, m, l];
levels_to_try(Level) -> [Level].


%% The analysis of the payload inside one version, or undefined when the
%% payload does not fit into it.
%% The payload planned for one version, and the analysis of that plan inside
%% it.  This is the only place where a plan is compared with the capacity of a
%% version.
-spec fit_at_version([request()], version(), ecc_level(), options()) ->
    analysis_info() | undefined.
fit_at_version(Requests, Version, EccLevel, Options) ->
    fit(planned(Requests, cci(Version), Options), Version, EccLevel).


%% Data of an explicitly requested mode has to be in the mode's own character
%% set (7.4.2-7.4.6).  A byte request takes any binary and may name the
%% interpretation of its bytes, an `auto' request gets its mode from the
%% optimizer, and the separator of a formatted message carries no data at
%% all.  The check is idempotent: the items it returns may be checked again
%% on their way to the tables.
-spec check_requests([request()], options()) -> [item()] | no_return().
check_requests(Requests, Options) when is_list(Requests), Requests =/= [] ->
    DefaultEci = maps:get(eci, Options),
    [check_request(Request, DefaultEci) || Request <- Requests];
check_requests(Requests, _Options) ->
    error({invalid_requests, Requests}).


%% The separator marker of the pipeline passes through untouched: a blob
%% divides its fields at the GS character and puts a marker between them, and
%% the fold that turns the marker into data happens after the plan is made.
check_request(fnc1, _DefaultEci) -> fnc1;
check_request({auto, Data}, _DefaultEci) when is_binary(Data) -> {auto, Data};
check_request({byte, Data}, DefaultEci) when is_binary(Data) ->
    {byte, DefaultEci, Data};
check_request({byte, Eci, Data}, _DefaultEci)
  when is_integer(Eci), Eci >= 0, Eci =< ?ECI_MAX, is_binary(Data) ->
    {byte, Eci, Data};
check_request({numeric, Data}, _DefaultEci) when is_binary(Data) ->
    check_in_mode(numeric, Data);
check_request({numeric, ?ECI_DEFAULT, Data}, _DefaultEci) when is_binary(Data) ->
    check_in_mode(numeric, Data);
check_request({alphanumeric, Data}, _DefaultEci) when is_binary(Data) ->
    check_in_mode(alphanumeric, Data);
check_request({alphanumeric, ?ECI_DEFAULT, Data}, _DefaultEci) when is_binary(Data) ->
    check_in_mode(alphanumeric, Data);
check_request(Request, _DefaultEci) ->
    error({invalid_request, Request}).

check_in_mode(Mode, Data) ->
    case first_out_of_mode(Mode, Data, 0) of
        none -> {Mode, ?ECI_DEFAULT, Data};
        Position -> error({invalid_data_for_mode, Mode, Position})
    end.


first_out_of_mode(_Mode, <<>>, _Position) -> none;
first_out_of_mode(Mode, <<Char, Rest/binary>>, Position) ->
    case in_mode(Mode, Char) of
        true -> first_out_of_mode(Mode, Rest, Position + 1);
        false -> Position
    end.


%% The character sets: the ten digits of 7.4.3 and the 45 characters of
%% the alphanumeric mode.
in_mode(numeric, Char) when Char >= $0, Char =< $9 -> true;
in_mode(alphanumeric, Char) when Char >= $0, Char =< $9 -> true;
in_mode(alphanumeric, Char) when Char >= $A, Char =< $Z -> true;
in_mode(alphanumeric, Char)
  when Char =:= $\s; Char =:= $$; Char =:= $%; Char =:= $*; Char =:= $+;
       Char =:= $-; Char =:= $.; Char =:= $/; Char =:= $: -> true;
in_mode(_Mode, _Char) ->
    false.


%% The requests turned into the items of the data stream: an `auto' request
%% is split and given modes by the optimizer, an explicit one is taken as it
%% was asked with its interpretation — the tag of the segment, else the one
%% the settings named for the whole message — and a separator stays the
%% marker it was named as until the fold turns it into data.
-spec plan_segments([request()], cci_widths(), eci()) -> [item()].
plan_segments(Requests, Cci, DefaultEci) ->
    lists:flatmap(fun({auto, Data}) ->
                          [{Mode, DefaultEci, Part}
                           || {Mode, Part} <- optimize_auto(Data, Cci)];
                     (Segment) -> [Segment]
                  end, Requests).


%% The same for a group of versions: they share the widths of the character
%% count indicators, so the payload is planned once and judged version by
%% version after that.
-spec fitting_versions([request()], tuple(), ecc_level(), options()) ->
    [analysis_info()].
fitting_versions(Requests, Group, EccLevel, Options) ->
    Planned = planned(Requests, cci_map(Group), Options),
    {StartVersion, FinishVersion, _Digit, _AlphaNum, _Byte, _Kanji} = Group,
    [Info || Version <- lists:seq(StartVersion, FinishVersion),
            Info <- [fit(Planned, Version, EccLevel)],
            Info =/= undefined].


%% The payload as far as any version can be judged by it: the folded plan of
%% segments, the widths they were planned against, and the bits the settings
%% take from the data of every symbol.
-spec planned([request()], cci_widths(), options()) -> planned().
planned(Requests, Cci, Options) ->
    Items = plan_segments(Requests, Cci, maps:get(eci, Options)),
    {fold_separators(Items, maps:get(format, Options) =/= none),
     Cci, bit_size(prefix(Options))}.

%% Does the planned payload fit into one version at one level?
-spec fit(planned(), version(), ecc_level()) -> analysis_info() | undefined.
fit({Plan, Cci, Reserved}, Version, EccLevel) ->
    case {total_bits(Plan, Cci), lists:keyfind({Version, EccLevel}, 1, ?CAPACITY)} of
        {TotalBits, {_, {MaxBits, EccSpec}}} when TotalBits + Reserved =< MaxBits ->
            #{version => Version, ecc_level => EccLevel, max_bits => MaxBits,
              ecc_spec => EccSpec, plan => Plan};
        _ ->
            undefined
    end.


%% Bits the planned segments take in the data stream of a version group: the
%% packed segments plus the ECI headers the walk of the stream calls for, the
%% interpretation in effect starting at the default of 7.3.2.
-spec total_bits([segment()], cci_widths()) -> non_neg_integer().
total_bits(Plan, Cci) ->
    {Total, _Current} = lists:foldl(
                          fun({Mode, Eci, Data}, {Acc, Current}) ->
                                  {Acc + bit_size(eci_switch(Mode, Eci, Current))
                                   + segment_bits(Mode, chars(Mode, Data), Cci),
                                   next_eci(Mode, Eci, Current)}
                          end, {0, ?ECI_DEFAULT}, Plan),
    Total.


%% The character count indicator widths of the version group of 7.4.1, Table 3
%% as a mode -> bits map, so that the mode of a segment is the only thing the
%% rest of the code has to look at.
cci_map({_Start, _Finish, Digit, AlphaNum, Byte, _Kanji}) ->
    #{numeric => Digit, alphanumeric => AlphaNum, byte => Byte}.


%% Bits a segment takes in the data stream: the mode indicator, the
%% character count indicator and the packed characters.
segment_bits(Mode, Chars, Cci) ->
    4 + maps:get(Mode, Cci) + payload_bits(Mode, Chars).


%% The densities of 7.4.3-7.4.6: 10/7/4 bits per 3/2/1 digits, 11/6 bits per
%% 2/1 alphanumeric characters, 8 bits per byte.
payload_bits(numeric, Chars) ->
    (Chars div 3) * 10 + element(Chars rem 3 + 1, {0, 4, 7});
payload_bits(alphanumeric, Chars) ->
    (Chars div 2) * 11 + (Chars rem 2) * 6;
payload_bits(byte, Chars) ->
    Chars * 8.


%% The number of characters of the data: the byte size in every mode
%% implemented so far, zero in a mode indicator that carries none, and
%% different again once kanji counts characters instead of bytes.
chars(_Mode, Data) -> byte_size(Data).


%% ---------------------------------------------------------------------------
%% Choosing the mode of the data (appendix J)
%% ---------------------------------------------------------------------------

%% A mode switch costs the 4 bits of the mode indicator plus the character
%% count indicator, 20 bits at most.  Absorbing a run of a narrower mode into
%% a wider segment pays only while the more expensive characters stay cheaper
%% than that switch, so a span of 40 narrower characters is enough to see
%% every switch the standard can ask for.
-define(MODE_WINDOW, 40).


%% The plan of a request whose mode is free: the data is cut into runs of the
%% exclusive subsets of Table J.1, every boundary between two runs is a
%% candidate for a mode change, and the cheapest covering of the runs wins.
-spec optimize_auto(binary(), cci_widths()) -> [{mode(), binary()}].
optimize_auto(Data, Cci) ->
    {_Cost, Plan} = mode_plan(runs(Data), Cci),
    [{Mode, binary:part(Data, Start, Chars)}
     || {Mode, Start, Chars} <- lists:reverse(Plan)].


%% Maximal runs of characters of one mode: {Mode, Start, Length}.
-spec runs(binary()) -> [{mode(), non_neg_integer(), pos_integer()}].
runs(Data) -> runs(binary_to_list(Data), 0, []).

runs([], _Pos, Acc) ->
    lists:reverse(Acc);
runs([Char|Rest], Pos, Acc) ->
    Class = char_class(Char),
    case Acc of
        [{Class, Start, Len}|Tail] -> runs(Rest, Pos + 1, [{Class, Start, Len + 1}|Tail]);
        _ -> runs(Rest, Pos + 1, [{Class, Pos, 1}|Acc])
    end.


%% The mode of a character: the narrowest one that carries it.
-spec char_class(byte()) -> mode().
char_class(Char) when Char >= $0, Char =< $9 -> numeric;
char_class(Char) -> case in_mode(alphanumeric, Char) of
                        true -> alphanumeric;
                        false -> byte
                    end.


%% The modes ranked by how cheaply they carry a character.  The mode of a
%% segment is the widest of the classes of the runs it covers.
class_rank(numeric) -> 1;
class_rank(alphanumeric) -> 2;
class_rank(byte) -> 3.

mode_of_rank(1) -> numeric;
mode_of_rank(2) -> alphanumeric;
mode_of_rank(3) -> byte.


%% The walk over the runs: Runs are the ones left to process, Done the ones
%% before them with the closest first, and States the best plan of every
%% prefix of the data, the longest prefix first.  A state is {Cost, Plan},
%% where the plan holds the segments of the prefix in reverse order.
mode_plan(Runs, Cci) ->
    mode_plan(Runs, [], [{0, []}], Cci).

mode_plan([], _Done, [State|_], _Cci) ->
    State;
mode_plan([Run|Rest], Done, States, Cci) ->
    Best = best_plan([Run|Done], States, 0, {0, 0, 0}, 0, none, Cci),
    mode_plan(Rest, [Run|Done], [Best|States], Cci).


%% The candidates are the segments that end at the current run and start at
%% one of the runs walked so far.  The run and the plan of the data before it
%% are walked in step, so a candidate is priced by the mode that covers all
%% the runs of the segment.
best_plan([{Class, Start, Len}|Runs], [{Cost, Plan}|States], Chars, Counts, Rank, Best, Cci) ->
    Wider = max(Rank, class_rank(Class)),
    Chars2 = Chars + Len,
    Counts2 = add_count(Counts, Class, Len),
    Mode = mode_of_rank(Wider),
    Candidate = {Cost + segment_bits(Mode, Chars2, Cci), [{Mode, Start, Chars2}|Plan]},
    Better = case Best of
                 none -> Candidate;
                 {BestCost, _} when BestCost =< element(1, Candidate) -> Best;
                 _ -> Candidate
             end,
    Narrow = Chars2 - count_of_rank(Counts2, Wider),
    case Narrow > ?MODE_WINDOW of
        true -> Better;
        false -> best_plan(Runs, States, Chars2, Counts2, Wider, Better, Cci)
    end;
best_plan([], _States, _Chars, _Counts, _Rank, Best, _Cci) ->
    Best.


add_count({N1, N2, N3}, Class, Len) ->
    case class_rank(Class) of
        1 -> {N1 + Len, N2, N3};
        2 -> {N1, N2 + Len, N3};
        3 -> {N1, N2, N3 + Len}
    end.

count_of_rank({N1, N2, N3}, Rank) ->
    case Rank of
        1 -> N1;
        2 -> N2;
        3 -> N3
    end.


%% ---------------------------------------------------------------------------
%% The data bit stream (7.4.1-7.4.9)
%% ---------------------------------------------------------------------------

%% The segments of the plan as the bits they take: every segment as the mode
%% indicator, the character count indicator of the version and the packed
%% characters, with an ECI header in front of a byte segment whose
%% interpretation differs from the one in effect (7.4.2.1-7.4.2.3).
-spec items_to_bits([segment()], version()) -> bitstring().
items_to_bits(Plan, Version) ->
    Cci = cci(Version),
    element(1, lists:foldl(
                fun({Mode, Eci, Data}, {Acc, Current}) ->
                        Size = maps:get(Mode, Cci),
                        Chars = chars(Mode, Data),
                        {<<Acc/bitstring,
                           (eci_switch(Mode, Eci, Current))/bitstring,
                           (mode_indicator(Mode))/bitstring, Chars:Size,
                           (mode_bits(Mode, Data))/bitstring>>,
                         next_eci(Mode, Eci, Current)}
                end, {<<>>, ?ECI_DEFAULT}, Plan)).

%% The stream of the segments, closed with a terminator of up to four zero
%% bits (7.4.9).  The stream starts at the default interpretation; a plan
%% whose head carries an ECI header of its own is judged from that header on.
-spec plan_to_bits([segment()], version(), pos_integer()) -> bitstring().
plan_to_bits(Plan, Version, MaxBits) ->
    Bits = items_to_bits(Plan, Version),
    TerminatorSize = min(4, MaxBits - bit_size(Bits)),
    <<Bits/bitstring, 0:TerminatorSize>>.


%% ---------------------------------------------------------------------------
%% The format of the message (7.4.8) and the interpretations of its bytes
%% (7.4.2)
%% ---------------------------------------------------------------------------

%% The separators of the plan turned into the data of 7.4.8.2.  A literal
%% percent of an alphanumeric segment is doubled first — while a format is
%% on, a percent in the data of such a segment is read as a separator, so
%% only `%%' means a percent — and then every separator becomes the marker
%% the segment that follows it can carry as data: `%` in alphanumeric mode,
%% the GS byte in byte mode.  A separator between two numeric segments rides
%% the segment before it, and one with no carrier at all stands alone as the
%% shortest alphanumeric segment.  What comes out is plain segments; the
%% capacity, the split and the bit stream never see a marker again.
-spec fold_separators([item()], boolean()) -> [segment()].
fold_separators(Items, FormatOn) ->
    lists:reverse(fold_back(escape_percents(Items, FormatOn), [])).

escape_percents(Items, false) ->
    Items;
escape_percents(Items, true) ->
    [escape_item(Item) || Item <- Items].

%% Only alphanumeric segments read a percent as a separator (7.4.8.2), so
%% only there a literal percent must be doubled; in a byte segment the
%% separator is the GS character and a percent is an ordinary data byte.
escape_item({alphanumeric, Eci, Data}) -> {alphanumeric, Eci, escape_percents(Data)};
escape_item(Item) -> Item.

escape_percents(<<$%, Rest/binary>>) -> <<$%, $%, (escape_percents(Rest))/binary>>;
escape_percents(<<Char, Rest/binary>>) -> <<Char, (escape_percents(Rest))/binary>>;
escape_percents(<<>>) -> <<>>.

%% The next segment carries the separator when it can, the one before it
%% otherwise, and a marker stands alone when neither can.
fold_back([fnc1, {alphanumeric, Eci, Data} | Rest], Acc) ->
    fold_back(Rest, [{alphanumeric, Eci, <<$%, Data/binary>>} | Acc]);
fold_back([fnc1, {byte, Eci, Data} | Rest], Acc) ->
    fold_back(Rest, [{byte, Eci, <<?GS, Data/binary>>} | Acc]);
fold_back([fnc1 | Rest], [{alphanumeric, Eci, Data} | Acc]) ->
    fold_back(Rest, [{alphanumeric, Eci, <<Data/binary, $%>>} | Acc]);
fold_back([fnc1 | Rest], [{byte, Eci, Data} | Acc]) ->
    fold_back(Rest, [{byte, Eci, <<Data/binary, ?GS>>} | Acc]);
fold_back([fnc1 | Rest], Acc) ->
    fold_back([{alphanumeric, ?ECI_DEFAULT, <<$%>>} | Rest], Acc);
fold_back([Item | Rest], Acc) ->
    fold_back(Rest, [Item | Acc]);
fold_back([], Acc) ->
    Acc.


%% The ECI header a segment switches the interpretation to, or nothing when
%% the segment needs no switch: byte mode under an interpretation other than
%% the one in effect.  The other modes carry character sets of their own
%% (Table 5) and are read the same under every interpretation.
-spec eci_switch(mode(), eci(), eci()) -> bitstring().
eci_switch(byte, Eci, Eci) -> <<>>;
eci_switch(byte, Eci, _Current) -> eci_header(Eci);
eci_switch(_Mode, _Eci, _Current) -> <<>>.

%% The interpretation in effect after the segment.
next_eci(byte, Eci, _Current) -> Eci;
next_eci(_Mode, _Eci, Current) -> Current.

%% The header of 7.4.2.2, Table 4: the mode indicator and a designation of
%% 8, 16 or 24 bits, marked by its leading bits.
eci_header(Eci) when Eci =< 16#7F ->
    <<?MI_ECI/bitstring, 0:1, Eci:7>>;
eci_header(Eci) when Eci =< 16#3FFF ->
    <<?MI_ECI/bitstring, 2:2, Eci:14>>;
eci_header(Eci) ->
    <<?MI_ECI/bitstring, 6:3, Eci:21>>.


-spec cci(version()) -> cci_widths().
cci(Version) ->
    [Group] = [G || G <- ?CCI_SIZE, element(1, G) =< Version, Version =< element(2, G)],
    cci_map(Group).


mode_indicator(Mode) ->
    case Mode of
        numeric -> ?MI_DIGIT;
        alphanumeric -> ?MI_ALPHANUMERIC;
        byte -> ?MI_BYTE
    end.


%% The characters packed as 7.4.3-7.4.6 tells.
mode_bits(numeric, Data) -> numeric_bits(Data, <<>>);
mode_bits(alphanumeric, Data) -> alphanumeric_bits(Data, <<>>);
mode_bits(byte, Data) -> Data.


numeric_bits(<<A, B, C, Rest/binary>>, Acc) ->
    Value = digit(A) * 100 + digit(B) * 10 + digit(C),
    numeric_bits(Rest, <<Acc/bitstring, Value:10>>);
numeric_bits(<<A, B>>, Acc) ->
    Value = digit(A) * 10 + digit(B),
    <<Acc/bitstring, Value:7>>;
numeric_bits(<<A>>, Acc) ->
    Value = digit(A),
    <<Acc/bitstring, Value:4>>;
numeric_bits(<<>>, Acc) ->
    Acc.

digit(Digit) -> Digit - $0.


alphanumeric_bits(<<A, B, Rest/binary>>, Acc) ->
    Value = alphanumeric_value(A) * 45 + alphanumeric_value(B),
    alphanumeric_bits(Rest, <<Acc/bitstring, Value:11>>);
alphanumeric_bits(<<A>>, Acc) ->
    Value = alphanumeric_value(A),
    <<Acc/bitstring, Value:6>>;
alphanumeric_bits(<<>>, Acc) ->
    Acc.


%% The values of Table 5, the alphanumeric mode of 7.4.4.
alphanumeric_value(Char) when Char >= $0, Char =< $9 -> Char - $0;
alphanumeric_value(Char) when Char >= $A, Char =< $Z -> Char - $A + 10;
alphanumeric_value($ ) -> 36;
alphanumeric_value($$) -> 37;
alphanumeric_value($%) -> 38;
alphanumeric_value($*) -> 39;
alphanumeric_value($+) -> 40;
alphanumeric_value($-) -> 41;
alphanumeric_value($.) -> 42;
alphanumeric_value($/) -> 43;
alphanumeric_value($:) -> 44.


-spec get_remainder(version()) -> 0 | 3 | 4 |7.
get_remainder(Version) ->
    lists:nth(Version, ?REMAINDER_BITS).


%% 7.4.10: the zero bits are appended only when the stream does not end on a
%% codeword boundary, so an already aligned stream goes straight to the
%% 0xEC / 0x11 pad codewords; a whole zero byte there would be a deviation
%% (the reference encoder segno does insert one).
-spec pad_to_capacity(bitstring(), pos_integer()) -> binary().
pad_to_capacity(Bin, TotalSizeBits) ->
    TotalSize = TotalSizeBits div 8,
    Bin1 = case bit_size(Bin) rem 8 of
               0 -> Bin;
               Size -> <<Bin/bits, 0:(8 - Size)>>
           end,
    PaddingSize = TotalSize - byte_size(Bin1),
    Padding = binary:copy(<<?PAD_0, ?PAD_1>>, PaddingSize bsr 1),
    case PaddingSize band 1 of
        0 -> <<Bin1/bitstring, Padding/binary>>;
        1 -> <<Bin1/bitstring, Padding/binary, ?PAD_0>>
    end.


%% Splits the data into the blocks of the version and adds the recovery
%% codes to every block.
-spec generate_ecc_blocks(binary(), ecc_spec()) -> [{binary(), binary()}].
generate_ecc_blocks(Bin, EccSpec) ->
    generate_ecc(Bin, EccSpec, []).


generate_ecc(Bin, [{C, L, D}|T], Acc) ->
    {Result, Bin0} = generate_ecc0(Bin, C, L, D, []),
    generate_ecc(Bin0, T, [Result|Acc]);
generate_ecc(<<>>, [], Acc) ->
    lists:flatten(lists:reverse(Acc)).


generate_ecc0(Bin, Count, TotalLength, BlockLength, Acc) when byte_size(Bin) >= BlockLength, Count > 0 ->
    <<Block:BlockLength/binary, Bin0/binary>> = Bin,
    EC = rs:parity(Block, TotalLength - BlockLength),
    generate_ecc0(Bin0, Count - 1, TotalLength, BlockLength, [{Block, EC}|Acc]);
generate_ecc0(Bin, 0, _, _, Acc) ->
    {lists:reverse(Acc), Bin}.



%%
bch_code(Byte, Poly) ->
    MSB = msb(Poly),
    Byte0 = Byte bsl (MSB - 1),
    bch_code(Byte0, Poly, MSB).


%%
embed_data(Dim, AlignmentCoords, Remainder, Codewords) ->
    FlippedTemplate = flip(template(Dim, AlignmentCoords)),
    FlippedMatrix = embed_data(FlippedTemplate, <<Codewords/binary, 0:Remainder>>, []),
    flip(FlippedMatrix).

%
flip(L) ->
    flip(L, []).
flip([[]|T], Acc) ->
    [[] || [] <- T], % guard check
    [lists:reverse(L) || L <- Acc];
flip(L, Acc) ->
    Heads = [H || [H|_] <- L],
    Tails = [T || [_|T] <- L],
    flip(Tails, [Heads|Acc]).

%%
template(Dim, AC) ->
    template(1, Dim, AC, []).
%
template(Y, Max, AC, Acc) when Y =< Max->
    Row = template_row(1, Y, Max, AC, []),
    template(Y + 1, Max, AC, [Row|Acc]);
template(_, _, _, Acc) ->
    lists:reverse(Acc).
%
template_row(X, Y, Max, AC, Acc) when X =< Max ->
    Ref = template_ref(X, Y, Max, AC),
    template_row(X + 1, Y, Max, AC, [Ref|Acc]);
template_row(_, _, _, _, Acc) ->
    lists:reverse(Acc).
%
template_ref(X, Y, Max, _AC)
  when (X =< 8 andalso Y =< 8)
  orelse (X =< 8 andalso Y > Max - 8)
  orelse (X > Max - 8 andalso Y =< 8) ->
    f;
template_ref(X, Y, Max, _AC)
  when (X =:= 9 andalso Y =/= 7 andalso (Y =< 9 orelse Max - Y =< 7))
  orelse (Y =:= 9 andalso X =/= 7 andalso (X =< 9 orelse Max - X =< 7)) ->
    m;
template_ref(X, Y, Max, _AC)
  when Max >= 45
  andalso ((X < 7 andalso Max - Y =< 10)
  orelse (Max - X =< 10 andalso Y < 7)) ->
    v;
template_ref(X, Y, _Max, AC) ->
    case is_alignment_bit(X, Y, AC) of
        true ->
            a;
        false ->
            template_ref0(X, Y)
    end.
%
template_ref0(X, Y)
  when X =:= 7
  orelse Y =:= 7 ->
    t;
template_ref0(_, _) ->
    d.

%%
is_alignment_bit(X, Y, [{Xa, Ya}|_])
  when (X >= Xa - 2
  andalso X =< Xa + 2
  andalso Y >= Ya - 2
  andalso Y =< Ya + 2) ->
    true;
is_alignment_bit(X, Y, [_|T]) ->
    is_alignment_bit(X, Y, T);
is_alignment_bit(_X, _Y, []) ->
    false.


% deal with row 7 exceptional case
embed_data([HA, HB, H, HC, HD|T], Codewords, Acc) when length(T) =:= 4 -> % skip row 7
    {HA0, HB0, Codewords0} = embed_data(HA, HB, Codewords, [], []),
    {HC0, HD0, Codewords1} = embed_data_reversed(HC, HD, Codewords0),
    embed_data(T, Codewords1, [HD0, HC0, H, HB0, HA0|Acc]);
% normal case
embed_data([HA, HB, HC, HD|T], Codewords, Acc) ->
    {HA0, HB0, Codewords0} = embed_data(HA, HB, Codewords, [], []),
    {HC0, HD0, Codewords1} = embed_data_reversed(HC, HD, Codewords0),
    embed_data(T, Codewords1, [HD0, HC0, HB0, HA0|Acc]);
embed_data([], <<>>, Acc) ->
    lists:reverse(Acc).

embed_data([d|T0], [d|T1], <<A:1, B:1, Codewords/bits>>, StreamA, StreamB) ->
    embed_data(T0, T1, Codewords, [A|StreamA], [B|StreamB]);
embed_data([d|T0], [B|T1], <<A:1, Codewords/bits>>, StreamA, StreamB) ->
    embed_data(T0, T1, Codewords, [A|StreamA], [B|StreamB]);
embed_data([A|T0], [d|T1], <<B:1, Codewords/bits>>, StreamA, StreamB) ->
    embed_data(T0, T1, Codewords, [A|StreamA], [B|StreamB]);
embed_data([A|T0], [B|T1], Codewords, StreamA, StreamB) ->
    embed_data(T0, T1, Codewords, [A|StreamA], [B|StreamB]);
embed_data([], [], Codewords, StreamA, StreamB) ->
    {lists:reverse(StreamA), lists:reverse(StreamB), Codewords}.

embed_data_reversed(A, B, Codewords) ->
    {A0, B0, Codewords0} = embed_data(lists:reverse(A), lists:reverse(B), Codewords, [], []),
    {lists:reverse(A0), lists:reverse(B0), Codewords0}.




%% Internal

%
bch_code(Byte, Poly, MSB) ->
    case msb(Byte) >= MSB of
        true ->
            Byte0 = Byte bxor (Poly bsl (msb(Byte) - MSB)),
            bch_code(Byte0, Poly, MSB);
        false ->
            Byte
    end.

%% Most Significant Bit
msb(0) -> 0;
msb(Byte) -> msb(Byte, 0).

msb(0, Count) -> Count;
msb(Byte, Count) -> msb(Byte bsr 1, Count + 1).




merge_blocks(BlocksWithECC) ->
    {DataBlocks, ECCBlocks} = lists:unzip(BlocksWithECC),
    Data = transp_blocks(DataBlocks),
    ECC = transp_blocks(ECCBlocks),
    <<Data/binary, ECC/binary>>.

transp_blocks(Blocks) ->
    {Rest, Row} =
        lists:foldl(fun(<<B>>, {BlocksAcc, RowAcc}) ->
                           {BlocksAcc, <<RowAcc/binary, B>>};
                       (<<B, Rest/binary>>, {BlocksAcc, RowAcc}) ->
                           {[Rest | BlocksAcc], <<RowAcc/binary, B>>}
                    end, {[], <<>>}, Blocks),
    if Rest == [] -> Row;
       true -> <<Row/binary, (transp_blocks(lists:reverse(Rest)))/binary >>
    end.




-spec mask(MaskType :: 0..7, Row :: non_neg_integer(), Col :: non_neg_integer()) -> 0 | 1.
mask(MaskType, Row, Col) ->
    M = mask1(MaskType, Row, Col),
    if M -> 1; true -> 0 end.

-spec mask1(MaskType :: 0..7, Row :: non_neg_integer(), Col :: non_neg_integer()) -> boolean().
mask1(2#000, Row, Col) -> ((Row + Col) rem 2) == 0;
mask1(2#001, Row, _Col) -> (Row rem 2) == 0;
mask1(2#010, _Row, Col) -> (Col rem 3) == 0;
mask1(2#011, Row, Col) -> ((Row + Col) rem 3) == 0;
mask1(2#100, Row, Col) -> ((Row div 2 + Col div 3) rem 2) == 0;
mask1(2#101, Row, Col) -> ((Row * Col) rem 2 + (Row * Col) rem 3) == 0;
mask1(2#110, Row, Col) -> (((Row * Col) rem 2 + (Row * Col) rem 3) rem 2) == 0;
mask1(2#111, Row, Col) -> (((Row + Col) rem 2 + (Row * Col) rem 3) rem 2) == 0.


dim(Version) ->
    17 + Version * 4.


version_info_bits(Version) when Version < 7 ->
    <<>>;
version_info_bits(Version) when Version =< 40 ->
    BCH = bch_code(Version, ?VERSION_INFO_POLY),
    <<Version:6, BCH:12>>.

format_info_bits(EccLevel, MaskType) ->
    Info = (ecc(EccLevel) bsl 3) bor MaskType,
    BCH = bch_code(Info, ?FORMAT_INFO_POLY),
    InfoWithEcc = (Info bsl 10) bor BCH,
    Value = InfoWithEcc bxor ?FORMAT_INFO_MASK,
    <<Value:15>>.

%% The level indicators of Table 12, 7.9.1.
ecc(l) -> 2#01;
ecc(m) -> 2#00;
ecc(q) -> 2#11;
ecc(h) -> 2#10.

alignment_patterns(Version) ->
    D = dim(Version),
    L = lists:nth(Version, ?ALIGNMENT_BLOCKS),
    L0 = [{X + 1, Y + 1} || X <- L, Y <- L],
    L1 = [{X, Y} || {X, Y} <- L0, isnt_finder_region(D, X, Y)],
    % Change the natural sort order so that rows have greater weight than columns
    F = fun
           ({X1, Y}, {X2, Y}) -> X1 =< X2;
           ({_, Y1}, {_, Y2}) -> Y1 < Y2
        end,
    lists:sort(F, L1).

%% The patterns of the three finder patterns' regions are left out: the
%% alignment pattern would coincide with a finder pattern there. In 1-based
%% coordinates the centres of the symbol corners are 7 and Dim - 6, so only
%% those exact positions have to be skipped.
isnt_finder_region(D, X, Y) ->
    not (
           (X =:= 7 andalso Y =:= 7)
    orelse (X =:= 7 andalso Y =:= D - 6)
    orelse (X =:= D - 6 andalso Y =:= 7)
    ).


%%
finder_bits() ->
    ?FINDER_BITS.
%%
alignment_bits(AC) ->
    Repeats = composite_ac(AC, []),
    alignment_bits(Repeats, <<>>).
alignment_bits([H|T], Acc) ->
    Bits0 = bits_duplicate(<<31:5>>, H),
    Bits1 = bits_duplicate(<<17:5>>, H),
    Bits2 = bits_duplicate(<<21:5>>, H),
    Bits = bits_append([Bits0, Bits1, Bits2, Bits1, Bits0]),
    alignment_bits(T, <<Acc/bits, Bits/bits>>);
alignment_bits([], Acc) ->
    Acc.
%
composite_ac([{_, Row}|T], Acc) ->
    N = 1 + length([{X, Y} || {X, Y} <- T, Y =:= Row]),
    T0 = [{X, Y} || {X, Y} <- T, Y =/= Row],
    composite_ac(T0, [N|Acc]);
composite_ac([], Acc) ->
    lists:reverse(Acc).

%%
timing_bits(Dim, AC) ->
    Length = Dim - 16,
    % alignment pattern start coordinates, to trigger bit skipping
    TH = timing_bits(1, Length, [X - 8 - 2 || {X, 7} <- AC], <<>>),
    TV = timing_bits(1, Length, [Y - 8 - 2 || {7, Y} <- AC], <<>>),
    <<TH/bits, TV/bits>>.
%
timing_bits(N, Max, A, Acc) when N =< Max ->
    case lists:member(N, A) of
        true -> % skip the alignment pattern
            timing_bits(N + 5, Max, A, Acc);
        false ->
            Bit = N band 1,
            timing_bits(N + 1, Max, A, <<Acc/bits, Bit:1>>)
    end;
timing_bits(_, _, _, Acc) ->
    Acc.




%%
finalize(Dim, FMT, VSN, QZ, Matrix) ->
    M = format_bits(FMT),
    V = version_bits(VSN),
    FinalMatrix = overlay_format(Matrix, M, V, []),
    QBitLength = (Dim + QZ * 2) * QZ,
    Q = <<0:QBitLength>>,
    Bin = encode_bits(FinalMatrix, QZ, Q),
    <<Bin/bits, Q/bits>>.

%%
format_bits(Bin) ->
    <<A:7, C:1, E:7>> = bits_reverse(Bin),
    <<B:8, D:7>> = Bin,
    <<A:7, B:8, C:1, D:7, 1:1, E:7>>.

%%
version_bits(Bin) ->
    VTop = bits_reverse(Bin),
    VLeft = version_bits(VTop, []),
    <<VTop/bits, VLeft/bits>>.
%
version_bits(<<X:3/bits, Bin/bits>>, Acc) ->
    version_bits(Bin, [X|Acc]);
version_bits(<<>>, Acc) ->
    version_bits(lists:reverse(Acc), <<>>, <<>>, <<>>).
%
version_bits([<<A:1, B:1, C:1>>|T], RowA, RowB, RowC) ->
    version_bits(T, <<RowA/bits, A:1>>, <<RowB/bits, B:1>>, <<RowC/bits, C:1>>);
version_bits([], RowA, RowB, RowC) ->
    bits_append([RowA, RowB, RowC]).

overlay_format([H|L], M, V, Acc) ->
    {M0, V0, Row} = overlay1(H, M, V, []),
    overlay_format(L, M0, V0, [Row|Acc]);
overlay_format([], <<>>, <<>>, Acc) ->
    lists:reverse(Acc).
%
overlay1([m|L], <<M0:1, M/bits>>, V, Acc) ->
    overlay1(L, M, V, [M0|Acc]);
overlay1([v|L], M, <<V0:1, V/bits>>, Acc) ->
    overlay1(L, M, V, [V0|Acc]);
overlay1([H|L], M, V, Acc) ->
    overlay1(L, M, V, [H|Acc]);
overlay1([], M, V, Acc) ->
    {M, V, lists:reverse(Acc)}.

%
encode_bits([H|T], QZ, Acc) ->
    Acc0 = encode_bits0(H, <<Acc/bits, 0:QZ>>),
    encode_bits(T, QZ, <<Acc0/bits, 0:QZ>>);
encode_bits([], _, Acc) ->
    Acc.

encode_bits0([H|T], Acc) when is_integer(H) ->
    encode_bits0(T, <<Acc/bits, H:1>>);
encode_bits0([], Acc) ->
    Acc.




%% Selects the lowest penalty candidate from a list of bit matrices
choose_matrix([H|T]) ->
    Score = score_candidate(H),
    select_candidate(T, 0, 0, Score, H).

select_candidate([H|T], Count, Mask, Score, C) ->
    case score_candidate(H) of
        X when X < Score ->
            select_candidate(T, Count + 1, Count + 1, X, H);
        _ ->
            select_candidate(T, Count + 1, Mask, Score, C)
    end;
select_candidate([], _, Mask, _Score, C) ->
    %?TTY({selected, Mask, {score, Score}}),
    {Mask, C}.

score_candidate(C) ->
    {Rule1Rows, Rule3Rows, Rule4} = scan_rows(C),
    {Rule1Cols, Rule3Cols, _} = scan_rows(rows_to_columns(C)),
    Rule2 = apply_penalty_rule_2(C),
    Total = Rule1Rows + Rule1Cols + Rule2 + Rule3Rows + Rule3Cols + Rule4,
    %?TTY({score, Total, [Rule1, Rule2, Rule3, Rule3, Rule4]}),
    Total.

%% The penalty rules of 7.8.3.1, Table 11.  Rules 1, 3 and 4 walk the rows
%% of the matrix once, and rules 1 and 3 walk the columns — the transposed
%% matrix is built once for the sake of both.  Rule 2 counts the squares of
%% 2 x 2 modules and is blind to the turn: the same squares make up the rows
%% and the columns, so it takes the matrix by rows only.

%% One walk over the rows of a matrix: the penalties of rules 1 and 3 and
%% the balance of the dark modules that rule 4 needs.  A row is cut into
%% runs of alike modules; the runs are what all three rules look at, so
%% the row is seen once and no cell is revisited.
scan_rows(Rows) ->
    scan_rows(Rows, 0, 0, 0, 0).
scan_rows([Row|T], Rule1, Rule3, Dark, All) ->
    Runs = runs(Row, []),
    scan_rows(T, Rule1 + rule1_runs(Runs, 0), rule3_runs(Runs, Rule3),
              Dark + dark_runs(Runs, 0), All + length(Row));
scan_rows([], Rule1, Rule3, Dark, All) ->
    % Rule 4 in whole 5% steps of the dark share.  A share of exactly
    % 45 or 55% pays one step; that border is unreachable in a real
    % symbol anyway, since dim is odd and dim * dim is never a
    % multiple of 20.
    {Rule1, Rule3, ?PENALTY_RULE_4 * (trunc(abs(Dark * 100 / All - 50)) div 5)}.

% A row cut into runs of alike modules: {Color, Length}.  A module is dark
% or light by the same test as everywhere else in the rules: 1 is dark, and
% everything else — a zero or a marker of a pattern not yet overlaid — is
% light, so a run does not break where a marker begins.
runs([], Acc) ->
    lists:reverse(Acc);
runs([1|T], Acc) ->
    {Len, T0} = run_dark(T, 1),
    runs(T0, [{1, Len}|Acc]);
runs([_|T], Acc) ->
    {Len, T0} = run_light(T, 1),
    runs(T0, [{0, Len}|Acc]).

run_dark([1|T], N) ->
    run_dark(T, N + 1);
run_dark(T, N) ->
    {N, T}.

run_light([H|T], N) when H =/= 1 ->
    run_light(T, N + 1);
run_light(T, N) ->
    {N, T}.

% Rule 1: every run of five modules and longer costs its length.
rule1_runs([{_, Len}|T], Acc) when Len >= 5 ->
    rule1_runs(T, Acc + ?PENALTY_RULE_1 + Len - 5);
rule1_runs([_|T], Acc) ->
    rule1_runs(T, Acc);
rule1_runs([], Acc) ->
    Acc.

% Rule 3: the finder pattern 1:1:3:1:1 of Table 11 read over the runs: a
% dark run that can supply the first bar, then runs of S, 3S and S modules,
% and a dark run long enough for the last bar.  Only the last run of the
% five may be longer than the pattern asks for, and the first one may be
% entered in the middle — the pattern may sit inside a longer run of its
% own colour.  The pattern counts only when it is preceded or followed by
% four light modules or the end of the line, which is the quiet zone of the
% symbol: the light run next to the side of the pattern, and that side must
% be a whole bar of S modules, since a longer run of its colour stands
% right there.
-spec rule3_runs([{0 | 1, pos_integer()}], non_neg_integer()) -> non_neg_integer().
rule3_runs(Runs, Acc) ->
    rule3_runs(none, Runs, Acc).

rule3_runs(_Prev, [], Acc) ->
    Acc;
rule3_runs(Prev, [Cur|T] = Runs, Acc) ->
    Acc1 = case finder3(Prev, Runs) of
               true -> Acc + ?PENALTY_RULE_3;
               false -> Acc
           end,
    rule3_runs(Cur, T, Acc1).

finder3(Prev, [{1, D1}, {0, S}, {1, T3}, {0, S}, {1, D3}|After])
  when T3 =:= 3 * S, D1 >= S, D3 >= S ->
    quiet_before(Prev, D1, S) orelse quiet_after(After, D3, S);
finder3(_, _) ->
    false.

quiet_before(none, D, D) -> true;
quiet_before({0, P}, D, S) when D =:= S, P >= 4 -> true;
quiet_before(_, _, _) -> false.

quiet_after([], D, D) -> true;
quiet_after([{0, N}|_], D, S) when D =:= S, N >= 4 -> true;
quiet_after(_, _, _) -> false.

dark_runs([{1, Len}|T], Acc) ->
    dark_runs(T, Acc + Len);
dark_runs([_|T], Acc) ->
    dark_runs(T, Acc);
dark_runs([], Acc) ->
    Acc.

%%
apply_penalty_rule_2(Candidate) ->
    ?PENALTY_RULE_2 * monochrome_squares(Candidate, 0).

% A block of one colour of M by N modules holds (M-1) * (N-1) squares of
% 2 x 2 modules, so the penalty of rule 2 is the number of those squares
% seen over every pair of neighbouring rows; the columns hold the very
% same squares, and no blocks have to be built to know it.
monochrome_squares([R1, R2|T], Acc) ->
    monochrome_squares([R2|T], Acc + squares_pair(R1, R2));
monochrome_squares(_, Acc) ->
    Acc.

squares_pair([A, B|T], [C, D|T0]) ->
    (case A =:= B andalso A =:= C andalso A =:= D of true -> 1; false -> 0 end) +
    squares_pair([B|T], [D|T0]);
squares_pair(_, _) ->
    0.


%
rows_to_columns(L) ->
    rows_to_columns(L, []).
rows_to_columns([[]|_], Acc) ->
    lists:reverse(Acc);
rows_to_columns(L, Acc) ->
    Heads = [H || [H|_] <- L],
    Tails = [T || [_|T] <- L],
    rows_to_columns(Tails, [Heads|Acc]).


-spec bits_duplicate(bitstring(), pos_integer()) -> bitstring().

bits_duplicate(Bitstring, 1) ->
    Bitstring;
bits_duplicate(Bitstring, CopiesNum) ->
    <<Bitstring/bits, (bits_duplicate(Bitstring, CopiesNum - 1))/bits>>.


-spec bits_append([bitstring()]) -> bitstring().

bits_append([]) -> <<>>;
bits_append([H | T]) ->
    <<H/bits, (bits_append(T))/bits>>.


-spec bits_reverse(bitstring()) -> bitstring().

bits_reverse(<<>>) -> <<>>;
bits_reverse(<<Bit:1, Bitstring/bits>>) ->
    << (bits_reverse(Bitstring))/bits, Bit:1 >>.

