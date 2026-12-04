-- Seed: 6938067334994601637,9127757137519758991

library ieee;
use ieee.std_logic_1164.all;

entity vxs is
  port (gofb : out std_logic; yfjhd : linkage std_logic; loukulh : buffer std_logic);
end vxs;

architecture wqacdnyhs of vxs is
  
begin
  -- Multi-driven assignments
  loukulh <= '0';
  loukulh <= 'H';
end wqacdnyhs;

library ieee;
use ieee.std_logic_1164.all;

entity pzsxp is
  port (hqkvq : inout time; ox : out std_logic; ydqxlt : in std_logic);
end pzsxp;

library ieee;
use ieee.std_logic_1164.all;

architecture fcxejy of pzsxp is
  signal a : std_logic;
begin
  evebfzmi : entity work.vxs
    port map (gofb => ox, yfjhd => a, loukulh => ox);
  
  -- Single-driven assignments
  hqkvq <= 16#48A.2_3_3_5# ms;
  
  -- Multi-driven assignments
  ox <= ydqxlt;
  ox <= 'Z';
  ox <= ydqxlt;
end fcxejy;

library ieee;
use ieee.std_logic_1164.all;

entity szakadpn is
  port (aur : out character; sok : out std_logic_vector(3 to 0); tfymp : inout std_logic; idt : linkage time);
end szakadpn;

library ieee;
use ieee.std_logic_1164.all;

architecture zffwsy of szakadpn is
  signal boccawyixv : std_logic;
  signal mv : std_logic;
  signal kgyvosl : std_logic;
  signal lxodz : time;
  signal pyfdsn : time;
begin
  abl : entity work.pzsxp
    port map (hqkvq => pyfdsn, ox => tfymp, ydqxlt => tfymp);
  wugyrcfyo : entity work.pzsxp
    port map (hqkvq => lxodz, ox => kgyvosl, ydqxlt => tfymp);
  lxfj : entity work.vxs
    port map (gofb => tfymp, yfjhd => mv, loukulh => boccawyixv);
  zgjnnx : entity work.vxs
    port map (gofb => boccawyixv, yfjhd => tfymp, loukulh => boccawyixv);
  
  -- Single-driven assignments
  aur <= 'v';
  
  -- Multi-driven assignments
  tfymp <= 'L';
  tfymp <= '-';
  tfymp <= 'W';
end zffwsy;



-- Seed after: 16049109332723572312,9127757137519758991
