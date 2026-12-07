-- Seed: 16686658384246479357,7483803100266808925

library ieee;
use ieee.std_logic_1164.all;

entity m is
  port (wu : inout integer; gld : linkage bit_vector(0 to 2); bbqek : in std_logic_vector(0 to 1));
end m;

architecture lywpoz of m is
  
begin
  -- Single-driven assignments
  wu <= 2#101#;
end lywpoz;

entity yeanujja is
  port (v : out integer);
end yeanujja;

library ieee;
use ieee.std_logic_1164.all;

architecture jlzptua of yeanujja is
  signal znyjzljih : std_logic_vector(0 to 1);
  signal akw : bit_vector(0 to 2);
begin
  vkehypgh : entity work.m
    port map (wu => v, gld => akw, bbqek => znyjzljih);
  
  -- Multi-driven assignments
  znyjzljih <= znyjzljih;
  znyjzljih <= ('Z', 'U');
end jlzptua;



-- Seed after: 2928881068218133901,7483803100266808925
