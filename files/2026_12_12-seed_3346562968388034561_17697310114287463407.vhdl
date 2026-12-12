-- Seed: 3346562968388034561,17697310114287463407

library ieee;
use ieee.std_logic_1164.all;

entity rm is
  port (qostbsp : buffer real; qic : linkage std_logic_vector(1 to 0); nwjt : out std_logic);
end rm;

architecture ozbhrjicju of rm is
  
begin
  -- Single-driven assignments
  qostbsp <= 2_1_2_0_4.34134;
end ozbhrjicju;

library ieee;
use ieee.std_logic_1164.all;

entity jggd is
  port (dwes : out std_logic_vector(3 to 0); pbf : buffer time);
end jggd;

library ieee;
use ieee.std_logic_1164.all;

architecture toqkc of jggd is
  signal mdjueqfa : std_logic_vector(1 to 0);
  signal ag : real;
  signal zvktes : real;
  signal lnitcno : std_logic;
  signal hg : std_logic_vector(1 to 0);
  signal zcl : real;
begin
  uxy : entity work.rm
    port map (qostbsp => zcl, qic => hg, nwjt => lnitcno);
  jkpz : entity work.rm
    port map (qostbsp => zvktes, qic => dwes, nwjt => lnitcno);
  ragxla : entity work.rm
    port map (qostbsp => ag, qic => mdjueqfa, nwjt => lnitcno);
  
  -- Single-driven assignments
  pbf <= pbf;
  
  -- Multi-driven assignments
  lnitcno <= '0';
end toqkc;



-- Seed after: 2869786014785802115,17697310114287463407
