-- Seed: 4576450027001772177,2259663154338362583

library ieee;
use ieee.std_logic_1164.all;

entity po is
  port (vqpgybhd : inout std_logic_vector(3 to 1); bifgj : buffer real; oxsva : out integer);
end po;

architecture z of po is
  
begin
  -- Single-driven assignments
  oxsva <= 1_1_2;
  bifgj <= 0.03;
  
  -- Multi-driven assignments
  vqpgybhd <= vqpgybhd;
  vqpgybhd <= vqpgybhd;
end z;

library ieee;
use ieee.std_logic_1164.all;

entity fesfyubw is
  port (ylpdk : buffer std_logic_vector(4 to 3); hxjhtgj : linkage integer);
end fesfyubw;

library ieee;
use ieee.std_logic_1164.all;

architecture pniqlxoz of fesfyubw is
  signal th : integer;
  signal ldjgh : real;
  signal niybipr : std_logic_vector(3 to 1);
  signal bhjhwg : integer;
  signal ylvqtyyrs : real;
  signal q : std_logic_vector(3 to 1);
  signal dhrhyur : integer;
  signal himoaqag : real;
  signal kvvh : std_logic_vector(3 to 1);
  signal m : integer;
  signal wa : real;
  signal voncfpnhh : std_logic_vector(3 to 1);
begin
  jvncdvev : entity work.po
    port map (vqpgybhd => voncfpnhh, bifgj => wa, oxsva => m);
  qqutidfv : entity work.po
    port map (vqpgybhd => kvvh, bifgj => himoaqag, oxsva => dhrhyur);
  qfq : entity work.po
    port map (vqpgybhd => q, bifgj => ylvqtyyrs, oxsva => bhjhwg);
  fq : entity work.po
    port map (vqpgybhd => niybipr, bifgj => ldjgh, oxsva => th);
  
  -- Multi-driven assignments
  voncfpnhh <= q;
  kvvh <= ylpdk;
  ylpdk <= "";
end pniqlxoz;



-- Seed after: 15959662364519745123,2259663154338362583
