-- Seed: 11481446924264103414,14388069477362555709

entity bozipmbjn is
  port (cgyqhuzap : inout time);
end bozipmbjn;

architecture r of bozipmbjn is
  
begin
  
end r;

entity e is
  port (bkldzvls : buffer real);
end e;

architecture evnkc of e is
  
begin
  
end evnkc;

library ieee;
use ieee.std_logic_1164.all;

entity tzafruthbr is
  port (jds : linkage std_logic);
end tzafruthbr;

architecture epzobla of tzafruthbr is
  signal zvg : time;
  signal kjxmu : time;
begin
  lmgh : entity work.bozipmbjn
    port map (cgyqhuzap => kjxmu);
  ebacbl : entity work.bozipmbjn
    port map (cgyqhuzap => zvg);
end epzobla;

entity okks is
  port (sbx : in time; fcy : in real; kwtd : in bit_vector(4 downto 0); cqlgich : buffer real);
end okks;

library ieee;
use ieee.std_logic_1164.all;

architecture koomkrem of okks is
  signal d : time;
  signal swurcyduu : std_logic;
begin
  pzcdszva : entity work.tzafruthbr
    port map (jds => swurcyduu);
  g : entity work.bozipmbjn
    port map (cgyqhuzap => d);
  
  -- Single-driven assignments
  cqlgich <= 2#0_1.11#;
  
  -- Multi-driven assignments
  swurcyduu <= 'Z';
  swurcyduu <= 'H';
  swurcyduu <= swurcyduu;
  swurcyduu <= swurcyduu;
end koomkrem;



-- Seed after: 2675814132834638736,14388069477362555709
