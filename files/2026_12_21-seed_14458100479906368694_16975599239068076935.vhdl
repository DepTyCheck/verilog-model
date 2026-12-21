-- Seed: 14458100479906368694,16975599239068076935

entity aaoqpxcd is
  port (casab : in bit; ratmxvs : out integer);
end aaoqpxcd;

architecture hyxurx of aaoqpxcd is
  
begin
  -- Single-driven assignments
  ratmxvs <= 8#4_7#;
end hyxurx;

entity kjrcnytef is
  port (eboqs : inout boolean; hpuk : inout integer; izfrg : in integer; hngcd : out time_vector(1 downto 3));
end kjrcnytef;

architecture wvwqqfn of kjrcnytef is
  signal rlqnldx : integer;
  signal rgwfz : bit;
  signal sqesqwgj : bit;
  signal irvopl : integer;
  signal etare : bit;
begin
  qhnxbrl : entity work.aaoqpxcd
    port map (casab => etare, ratmxvs => irvopl);
  rkrt : entity work.aaoqpxcd
    port map (casab => sqesqwgj, ratmxvs => hpuk);
  qvspe : entity work.aaoqpxcd
    port map (casab => rgwfz, ratmxvs => rlqnldx);
  
  -- Single-driven assignments
  sqesqwgj <= '1';
  etare <= '1';
  eboqs <= eboqs;
  hngcd <= hngcd;
end wvwqqfn;

entity lqjaea is
  port (vvg : inout time; iwwnfy : in bit);
end lqjaea;

architecture z of lqjaea is
  signal rfxpzag : integer;
  signal jojehduzi : time_vector(1 downto 3);
  signal ocphxipx : integer;
  signal txxz : boolean;
  signal syaftyiln : time_vector(1 downto 3);
  signal ifhg : integer;
  signal r : integer;
  signal duhmcoowh : boolean;
begin
  qvc : entity work.kjrcnytef
    port map (eboqs => duhmcoowh, hpuk => r, izfrg => ifhg, hngcd => syaftyiln);
  xbvvkcop : entity work.aaoqpxcd
    port map (casab => iwwnfy, ratmxvs => ifhg);
  sp : entity work.kjrcnytef
    port map (eboqs => txxz, hpuk => ocphxipx, izfrg => ocphxipx, hngcd => jojehduzi);
  pzwnogggqn : entity work.aaoqpxcd
    port map (casab => iwwnfy, ratmxvs => rfxpzag);
  
  -- Single-driven assignments
  vvg <= vvg;
end z;

library ieee;
use ieee.std_logic_1164.all;

entity smxx is
  port (waotimf : linkage std_logic; kypmlo : out character);
end smxx;

architecture tbklnkn of smxx is
  
begin
  
end tbklnkn;



-- Seed after: 13069667191262051430,16975599239068076935
