-- Seed: 5518894603874437128,15087613411792430773

entity v is
  port (fy : linkage integer; m : out real);
end v;

architecture x of v is
  
begin
  -- Single-driven assignments
  m <= m;
end x;

library ieee;
use ieee.std_logic_1164.all;

entity t is
  port (g : out time; diaxo : out std_logic_vector(3 to 3));
end t;

architecture c of t is
  signal ia : real;
  signal naqldhzm : integer;
  signal dchkjgxf : real;
  signal vztxp : integer;
  signal d : real;
  signal zkvvgm : integer;
begin
  ltxdhb : entity work.v
    port map (fy => zkvvgm, m => d);
  vmltucch : entity work.v
    port map (fy => vztxp, m => dchkjgxf);
  xd : entity work.v
    port map (fy => naqldhzm, m => ia);
  
  -- Single-driven assignments
  g <= 3 ms;
  
  -- Multi-driven assignments
  diaxo <= diaxo;
  diaxo <= "0";
  diaxo <= "1";
  diaxo <= "U";
end c;



-- Seed after: 9784002057095881171,15087613411792430773
