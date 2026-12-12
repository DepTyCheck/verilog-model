-- Seed: 5796049982466600033,17111002878717095789

library ieee;
use ieee.std_logic_1164.all;

entity qyknmg is
  port (lggkhnp : in std_logic_vector(1 to 2); uxpiq : buffer severity_level);
end qyknmg;

architecture sn of qyknmg is
  
begin
  -- Single-driven assignments
  uxpiq <= NOTE;
end sn;

library ieee;
use ieee.std_logic_1164.all;

entity cf is
  port (mqnzv : inout std_logic_vector(4 to 3); ny : inout integer);
end cf;

library ieee;
use ieee.std_logic_1164.all;

architecture kaptkpeenm of cf is
  signal zrhgnca : severity_level;
  signal oeaynzxq : std_logic_vector(1 to 2);
begin
  xjtnmb : entity work.qyknmg
    port map (lggkhnp => oeaynzxq, uxpiq => zrhgnca);
  
  -- Multi-driven assignments
  mqnzv <= "";
  mqnzv <= "";
  mqnzv <= (others => '0');
end kaptkpeenm;

library ieee;
use ieee.std_logic_1164.all;

entity yngsaicgpi is
  port (yerwwwtraj : out std_logic);
end yngsaicgpi;

library ieee;
use ieee.std_logic_1164.all;

architecture txvsptpm of yngsaicgpi is
  signal tot : severity_level;
  signal jbcnkoicl : severity_level;
  signal radtols : std_logic_vector(1 to 2);
begin
  dzskl : entity work.qyknmg
    port map (lggkhnp => radtols, uxpiq => jbcnkoicl);
  ppcvbx : entity work.qyknmg
    port map (lggkhnp => radtols, uxpiq => tot);
  
  -- Multi-driven assignments
  yerwwwtraj <= 'X';
  yerwwwtraj <= yerwwwtraj;
  yerwwwtraj <= yerwwwtraj;
end txvsptpm;



-- Seed after: 14567947466116906509,17111002878717095789
