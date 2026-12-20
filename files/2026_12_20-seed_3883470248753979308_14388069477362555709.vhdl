-- Seed: 3883470248753979308,14388069477362555709

library ieee;
use ieee.std_logic_1164.all;

entity rupfe is
  port (dczyebq : out std_logic; rjinsfhb : inout std_logic);
end rupfe;

architecture rzxpuagfpz of rupfe is
  
begin
  -- Multi-driven assignments
  rjinsfhb <= rjinsfhb;
  rjinsfhb <= dczyebq;
  rjinsfhb <= 'U';
  rjinsfhb <= 'X';
end rzxpuagfpz;

entity wb is
  port (lmlwrzgs : buffer integer);
end wb;

library ieee;
use ieee.std_logic_1164.all;

architecture qh of wb is
  signal hw : std_logic;
begin
  zxx : entity work.rupfe
    port map (dczyebq => hw, rjinsfhb => hw);
  ldjaafu : entity work.rupfe
    port map (dczyebq => hw, rjinsfhb => hw);
  pja : entity work.rupfe
    port map (dczyebq => hw, rjinsfhb => hw);
  
  -- Single-driven assignments
  lmlwrzgs <= lmlwrzgs;
  
  -- Multi-driven assignments
  hw <= hw;
  hw <= 'W';
  hw <= hw;
end qh;



-- Seed after: 6331785989995954247,14388069477362555709
