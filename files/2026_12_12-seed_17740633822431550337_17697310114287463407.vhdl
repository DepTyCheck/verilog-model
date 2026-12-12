-- Seed: 17740633822431550337,17697310114287463407

library ieee;
use ieee.std_logic_1164.all;

entity cwffm is
  port (bllo : out std_logic_vector(1 to 0); otvn : buffer boolean);
end cwffm;

architecture lw of cwffm is
  
begin
  -- Multi-driven assignments
  bllo <= (others => '0');
  bllo <= bllo;
end lw;

library ieee;
use ieee.std_logic_1164.all;

entity cnudmflkzs is
  port (eqddgdvt : buffer integer; hen : buffer std_logic);
end cnudmflkzs;

library ieee;
use ieee.std_logic_1164.all;

architecture xsaus of cnudmflkzs is
  signal xwzanq : boolean;
  signal xbfnit : boolean;
  signal eqcavbiyg : boolean;
  signal hmgeipvtmk : std_logic_vector(1 to 0);
begin
  nvr : entity work.cwffm
    port map (bllo => hmgeipvtmk, otvn => eqcavbiyg);
  yuvdlhouy : entity work.cwffm
    port map (bllo => hmgeipvtmk, otvn => xbfnit);
  pme : entity work.cwffm
    port map (bllo => hmgeipvtmk, otvn => xwzanq);
  
  -- Single-driven assignments
  eqddgdvt <= eqddgdvt;
  
  -- Multi-driven assignments
  hmgeipvtmk <= hmgeipvtmk;
end xsaus;



-- Seed after: 8410918245558243745,17697310114287463407
