-- Seed: 18172525927517273207,14388069477362555709

library ieee;
use ieee.std_logic_1164.all;

entity fhk is
  port (uqnggewoyz : inout std_logic_vector(3 downto 4); kvzkft : inout std_logic_vector(3 to 2); ew : buffer real; sugdv : out boolean);
end fhk;

architecture dgjelyh of fhk is
  
begin
  -- Single-driven assignments
  sugdv <= FALSE;
  ew <= ew;
  
  -- Multi-driven assignments
  kvzkft <= (others => '0');
  kvzkft <= kvzkft;
end dgjelyh;

library ieee;
use ieee.std_logic_1164.all;

entity ecik is
  port (pxluq : inout std_logic_vector(2 downto 4));
end ecik;

library ieee;
use ieee.std_logic_1164.all;

architecture fnkrios of ecik is
  signal ecgnvjj : boolean;
  signal rqww : real;
  signal y : std_logic_vector(3 to 2);
  signal mawdcnlu : std_logic_vector(3 downto 4);
  signal ioni : boolean;
  signal ditaoiqzh : real;
  signal imtl : std_logic_vector(3 to 2);
  signal iwl : std_logic_vector(3 downto 4);
begin
  peekpgv : entity work.fhk
    port map (uqnggewoyz => iwl, kvzkft => imtl, ew => ditaoiqzh, sugdv => ioni);
  zpgvwlejm : entity work.fhk
    port map (uqnggewoyz => mawdcnlu, kvzkft => y, ew => rqww, sugdv => ecgnvjj);
  
  -- Multi-driven assignments
  pxluq <= "";
end fnkrios;



-- Seed after: 17949114116185254345,14388069477362555709
