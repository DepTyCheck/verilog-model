-- Seed: 14675462428373744264,9418493097342925883

library ieee;
use ieee.std_logic_1164.all;

entity ztx is
  port (lbz : in time; eoc : out integer; njjd : buffer std_logic; jz : linkage std_logic);
end ztx;

architecture lyawypjku of ztx is
  
begin
  -- Single-driven assignments
  eoc <= 8#5246#;
  
  -- Multi-driven assignments
  njjd <= 'W';
  njjd <= njjd;
  njjd <= njjd;
end lyawypjku;

entity vkpk is
  port (dfzw : in real);
end vkpk;

library ieee;
use ieee.std_logic_1164.all;

architecture ezviutcb of vkpk is
  signal rdaijml : std_logic;
  signal kto : integer;
  signal xw : time;
  signal kdygryrmz : std_logic;
  signal a : integer;
  signal x : std_logic;
  signal ho : std_logic;
  signal jy : integer;
  signal sws : std_logic;
  signal brlkrw : integer;
  signal qi : time;
begin
  sodnzv : entity work.ztx
    port map (lbz => qi, eoc => brlkrw, njjd => sws, jz => sws);
  nvl : entity work.ztx
    port map (lbz => qi, eoc => jy, njjd => ho, jz => x);
  apyjtmj : entity work.ztx
    port map (lbz => qi, eoc => a, njjd => sws, jz => kdygryrmz);
  df : entity work.ztx
    port map (lbz => xw, eoc => kto, njjd => sws, jz => rdaijml);
  
  -- Single-driven assignments
  qi <= qi;
  xw <= qi;
  
  -- Multi-driven assignments
  rdaijml <= 'L';
  ho <= 'L';
  x <= sws;
end ezviutcb;



-- Seed after: 11063827242206927185,9418493097342925883
