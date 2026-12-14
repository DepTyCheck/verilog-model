-- Seed: 5167557510123479609,6550258720498920545

library ieee;
use ieee.std_logic_1164.all;

entity lqo is
  port (jqo : buffer std_logic; atv : out real; hkow : out time);
end lqo;

architecture bs of lqo is
  
begin
  -- Multi-driven assignments
  jqo <= jqo;
  jqo <= jqo;
  jqo <= 'U';
  jqo <= 'Z';
end bs;

entity amncpld is
  port (bmgttpe : inout time; dcyistcgq : inout real; nadorlpxb : linkage integer);
end amncpld;

library ieee;
use ieee.std_logic_1164.all;

architecture zi of amncpld is
  signal dwqlhdq : time;
  signal chrscmrjbb : real;
  signal ro : std_logic;
begin
  ixtrz : entity work.lqo
    port map (jqo => ro, atv => chrscmrjbb, hkow => bmgttpe);
  vwx : entity work.lqo
    port map (jqo => ro, atv => dcyistcgq, hkow => dwqlhdq);
  
  -- Multi-driven assignments
  ro <= 'X';
  ro <= ro;
  ro <= 'U';
  ro <= ro;
end zi;



-- Seed after: 10084963222108883980,6550258720498920545
