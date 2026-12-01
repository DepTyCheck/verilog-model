-- Seed: 17514226133658155499,11309814752796497745

library ieee;
use ieee.std_logic_1164.all;

entity kekuit is
  port (lhaki : in integer; ryoyjdd : in integer; uiqunyymcp : inout time; g : inout std_logic_vector(2 downto 2));
end kekuit;

architecture sfar of kekuit is
  
begin
  -- Single-driven assignments
  uiqunyymcp <= 2#1.0_1_0# ps;
  
  -- Multi-driven assignments
  g <= g;
end sfar;

library ieee;
use ieee.std_logic_1164.all;

entity mfoshodrmu is
  port (nzaugs : buffer bit_vector(4 downto 0); ulexsbnzc : inout integer; puatfsgwaq : in time; zmqtu : out std_logic_vector(2 downto 2));
end mfoshodrmu;

library ieee;
use ieee.std_logic_1164.all;

architecture mjk of mfoshodrmu is
  signal qhs : time;
  signal npvnj : integer;
  signal abyehbfcv : time;
  signal mw : integer;
  signal xsyocrtu : std_logic_vector(2 downto 2);
  signal cbio : time;
  signal xnmwxrlnc : integer;
  signal qa : integer;
begin
  bckcin : entity work.kekuit
    port map (lhaki => qa, ryoyjdd => xnmwxrlnc, uiqunyymcp => cbio, g => xsyocrtu);
  r : entity work.kekuit
    port map (lhaki => mw, ryoyjdd => ulexsbnzc, uiqunyymcp => abyehbfcv, g => zmqtu);
  qr : entity work.kekuit
    port map (lhaki => xnmwxrlnc, ryoyjdd => npvnj, uiqunyymcp => qhs, g => zmqtu);
  
  -- Single-driven assignments
  qa <= ulexsbnzc;
  
  -- Multi-driven assignments
  zmqtu <= (others => '1');
end mjk;



-- Seed after: 7137754591510052329,11309814752796497745
