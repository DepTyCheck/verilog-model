-- Seed: 2616207329453793346,5146137579538277371

library ieee;
use ieee.std_logic_1164.all;

entity nk is
  port (drv : in real; kxolirgt : out std_logic_vector(3 downto 1));
end nk;

architecture qeki of nk is
  
begin
  -- Multi-driven assignments
  kxolirgt <= "WUH";
  kxolirgt <= kxolirgt;
  kxolirgt <= kxolirgt;
  kxolirgt <= ('1', 'W', 'U');
end qeki;

library ieee;
use ieee.std_logic_1164.all;

entity dkjttn is
  port (rqprbmas : linkage std_logic; umpfhm : inout real);
end dkjttn;

library ieee;
use ieee.std_logic_1164.all;

architecture bnga of dkjttn is
  signal lxwehabvst : std_logic_vector(3 downto 1);
begin
  cnj : entity work.nk
    port map (drv => umpfhm, kxolirgt => lxwehabvst);
  
  -- Single-driven assignments
  umpfhm <= umpfhm;
  
  -- Multi-driven assignments
  lxwehabvst <= lxwehabvst;
  lxwehabvst <= lxwehabvst;
end bnga;



-- Seed after: 3591953591784906608,5146137579538277371
