-- Seed: 3964077857895987867,2091696136730620127

library ieee;
use ieee.std_logic_1164.all;

entity ucxcvkdh is
  port (rtuyaekh : in time; wmnhwiaog : in time; mzqthi : buffer std_logic);
end ucxcvkdh;

architecture vbvacpyx of ucxcvkdh is
  
begin
  
end vbvacpyx;

library ieee;
use ieee.std_logic_1164.all;

entity igd is
  port (la : inout std_logic_vector(0 to 3); ktemeklaph : buffer std_logic);
end igd;

library ieee;
use ieee.std_logic_1164.all;

architecture byoszz of igd is
  signal fihlnyc : std_logic;
  signal awllemrfcx : time;
  signal u : time;
  signal gbyqalr : std_logic;
  signal m : time;
  signal fkbsimw : std_logic;
  signal mmmdmepg : time;
  signal j : time;
begin
  vdfshiois : entity work.ucxcvkdh
    port map (rtuyaekh => j, wmnhwiaog => mmmdmepg, mzqthi => fkbsimw);
  gtgdfip : entity work.ucxcvkdh
    port map (rtuyaekh => m, wmnhwiaog => m, mzqthi => gbyqalr);
  glhffk : entity work.ucxcvkdh
    port map (rtuyaekh => u, wmnhwiaog => u, mzqthi => fkbsimw);
  ahlvb : entity work.ucxcvkdh
    port map (rtuyaekh => j, wmnhwiaog => awllemrfcx, mzqthi => fihlnyc);
  
  -- Single-driven assignments
  mmmdmepg <= 2#1_1_0_0# ms;
  m <= m;
  j <= j;
  awllemrfcx <= 16#CD5# us;
  
  -- Multi-driven assignments
  ktemeklaph <= 'Z';
  ktemeklaph <= '0';
  fkbsimw <= 'W';
  ktemeklaph <= gbyqalr;
end byoszz;



-- Seed after: 10989023399141581455,2091696136730620127
