%% Data codewords before the recovery coding: mode indicator, number of
%% signs, packed data, terminator, the zero bits up to the codeword boundary
%% and only then the pad codewords 11101100 / 00010001.
%%
%% The vectors follow ISO/IEC 18004:2015, 7.4.9 (terminator) and 7.4.10
%% (bit stream to codewords); they were not taken from the module under test.
%% 7.4.10 adds the zero bits only when the stream does not end on a codeword
%% boundary, so an aligned stream is followed by the pad codewords directly.

-define(QRCODE_SEGMENT_VECTORS,
        [{numeric, m, <<"12345678901234567890">>, 1,
          [16#10, 16#50, 16#7B, 16#72, 16#31, 16#50, 16#31, 16#59,
           16#A9, 16#AD, 16#00, 16#EC, 16#11, 16#EC, 16#11, 16#EC]},
         {numeric, l, <<"1234567590">>, 1,
          [16#10, 16#28, 16#7B, 16#72, 16#2F, 16#70, 16#00, 16#EC,
           16#11, 16#EC, 16#11, 16#EC, 16#11, 16#EC, 16#11, 16#EC,
           16#11, 16#EC, 16#11]},
         {numeric, h, <<"1">>, 1,
          [16#10, 16#04, 16#40, 16#EC, 16#11, 16#EC, 16#11, 16#EC,
           16#11]},
         {alphanumeric, m, <<"HELLO WORLD">>, 1,
          [16#20, 16#5B, 16#0B, 16#78, 16#D1, 16#72, 16#DC, 16#4D,
           16#43, 16#40, 16#EC, 16#11, 16#EC, 16#11, 16#EC, 16#11]},
         {byte, m, <<"a1234567890">>, 1,
          [16#40, 16#B6, 16#13, 16#13, 16#23, 16#33, 16#43, 16#53,
           16#63, 16#73, 16#83, 16#93, 16#00, 16#EC, 16#11, 16#EC]},
         {byte, q, <<"Mixed 1234567890 mixed">>, 3,
          [16#41, 16#64, 16#D6, 16#97, 16#86, 16#56, 16#42, 16#03,
           16#13, 16#23, 16#33, 16#43, 16#53, 16#63, 16#73, 16#83,
           16#93, 16#02, 16#06, 16#D6, 16#97, 16#86, 16#56, 16#40,
           16#EC, 16#11, 16#EC, 16#11, 16#EC, 16#11, 16#EC, 16#11,
           16#EC, 16#11]}]).
