-- Seed: 7739717978240462378,15087613411792430773

library ieee;
use ieee.std_logic_1164.all;

entity zrpqx is
  port (zirgnsa : inout real; hvtp : out std_logic);
end zrpqx;

architecture lm of zrpqx is
  
begin
  -- Single-driven assignments
  zirgnsa <= 2#01.0#;
  
  -- Multi-driven assignments
  hvtp <= 'U';
  hvtp <= '0';
  hvtp <= 'X';
end lm;

entity gb is
  port (wya : out time; j : linkage severity_level; pav : buffer bit);
end gb;

library ieee;
use ieee.std_logic_1164.all;

architecture xbmf of gb is
  signal uplqrcga : std_logic;
  signal wyh : real;
begin
  rbnkazz : entity work.zrpqx
    port map (zirgnsa => wyh, hvtp => uplqrcga);
  
  -- Single-driven assignments
  pav <= pav;
  wya <= 2_2 ps;
  
  -- Multi-driven assignments
  uplqrcga <= 'Z';
  uplqrcga <= uplqrcga;
  uplqrcga <= uplqrcga;
end xbmf;



-- Seed after: 13878503382859464530,15087613411792430773
