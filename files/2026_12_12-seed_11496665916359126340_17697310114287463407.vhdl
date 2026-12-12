-- Seed: 11496665916359126340,17697310114287463407

library ieee;
use ieee.std_logic_1164.all;

entity pjgyffi is
  port (lfryb : buffer std_logic; a : linkage integer);
end pjgyffi;

architecture pddadytupk of pjgyffi is
  
begin
  -- Multi-driven assignments
  lfryb <= lfryb;
end pddadytupk;

library ieee;
use ieee.std_logic_1164.all;

entity edp is
  port (av : out std_logic; brdp : in real; jqfzc : linkage integer; pmco : inout bit);
end edp;

architecture wyy of edp is
  
begin
  -- Single-driven assignments
  pmco <= '0';
  
  -- Multi-driven assignments
  av <= 'U';
end wyy;

library ieee;
use ieee.std_logic_1164.all;

entity kqge is
  port (anpgn : out std_logic; pafx : out std_logic; szwpax : buffer integer; lkv : inout integer);
end kqge;

library ieee;
use ieee.std_logic_1164.all;

architecture fwyke of kqge is
  signal ydiwlq : integer;
  signal rfmcbuo : std_logic;
begin
  awtkhh : entity work.pjgyffi
    port map (lfryb => rfmcbuo, a => ydiwlq);
  
  -- Multi-driven assignments
  anpgn <= 'L';
  pafx <= 'W';
  pafx <= anpgn;
  anpgn <= '1';
end fwyke;

library ieee;
use ieee.std_logic_1164.all;

entity sknq is
  port (pljetah : out std_logic_vector(0 to 1); k : out std_logic_vector(3 downto 4); kel : linkage severity_level; xafrolyux : linkage integer);
end sknq;

library ieee;
use ieee.std_logic_1164.all;

architecture ch of sknq is
  signal yxross : integer;
  signal utrm : integer;
  signal xpyj : integer;
  signal hviixsn : std_logic;
  signal ho : std_logic;
begin
  r : entity work.kqge
    port map (anpgn => ho, pafx => hviixsn, szwpax => xpyj, lkv => utrm);
  lzuau : entity work.pjgyffi
    port map (lfryb => ho, a => xafrolyux);
  od : entity work.pjgyffi
    port map (lfryb => hviixsn, a => yxross);
  
  -- Multi-driven assignments
  k <= k;
  k <= k;
  k <= "";
end ch;



-- Seed after: 15214253184499914604,17697310114287463407
