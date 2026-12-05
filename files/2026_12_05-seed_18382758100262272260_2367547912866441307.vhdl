-- Seed: 18382758100262272260,2367547912866441307

library ieee;
use ieee.std_logic_1164.all;

entity vajdl is
  port (qbv : linkage std_logic; ccwkijk : linkage bit);
end vajdl;

architecture mb of vajdl is
  
begin
  
end mb;

library ieee;
use ieee.std_logic_1164.all;

entity lirsooi is
  port (ocqbzb : inout boolean; d : inout time; k : linkage std_logic_vector(3 to 0); nxj : out std_logic);
end lirsooi;

architecture tjkb of lirsooi is
  signal iob : bit;
begin
  jksybz : entity work.vajdl
    port map (qbv => nxj, ccwkijk => iob);
  
  -- Single-driven assignments
  d <= 2 min;
  
  -- Multi-driven assignments
  nxj <= '-';
  nxj <= nxj;
  nxj <= '0';
  nxj <= 'X';
end tjkb;

entity cniod is
  port (difmzj : buffer real; ssfigc : inout real; bz : linkage integer);
end cniod;

library ieee;
use ieee.std_logic_1164.all;

architecture kbumpyrif of cniod is
  signal tqijwpege : bit;
  signal adbtpben : std_logic;
  signal mpa : bit;
  signal oxmfjpm : std_logic_vector(3 to 0);
  signal hrwuhbp : time;
  signal txymqd : boolean;
  signal uqbtkcokvl : bit;
  signal iw : std_logic;
begin
  pzasuoof : entity work.vajdl
    port map (qbv => iw, ccwkijk => uqbtkcokvl);
  hliyjpgevh : entity work.lirsooi
    port map (ocqbzb => txymqd, d => hrwuhbp, k => oxmfjpm, nxj => iw);
  dzwbm : entity work.vajdl
    port map (qbv => iw, ccwkijk => mpa);
  qyktqpfeej : entity work.vajdl
    port map (qbv => adbtpben, ccwkijk => tqijwpege);
  
  -- Single-driven assignments
  ssfigc <= 4_1_0_2_1.111;
  difmzj <= 2#0010.1_0_0#;
  
  -- Multi-driven assignments
  adbtpben <= iw;
  iw <= '1';
  iw <= iw;
  oxmfjpm <= "";
end kbumpyrif;



-- Seed after: 12220071555958662572,2367547912866441307
