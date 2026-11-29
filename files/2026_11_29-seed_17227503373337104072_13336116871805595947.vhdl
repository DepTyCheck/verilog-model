-- Seed: 17227503373337104072,13336116871805595947

library ieee;
use ieee.std_logic_1164.all;

entity tbqnplg is
  port (trqbenk : inout std_logic_vector(2 downto 0));
end tbqnplg;

architecture peb of tbqnplg is
  
begin
  -- Multi-driven assignments
  trqbenk <= ('X', 'U', 'X');
end peb;

entity gt is
  port (pusjz : linkage integer);
end gt;

architecture yqyrzg of gt is
  
begin
  
end yqyrzg;

library ieee;
use ieee.std_logic_1164.all;

entity qvsxs is
  port (xyvm : out std_logic; fvtmvwzix : out std_logic);
end qvsxs;

library ieee;
use ieee.std_logic_1164.all;

architecture cwmmmilmu of qvsxs is
  signal ymrczfzi : std_logic_vector(2 downto 0);
  signal sk : std_logic_vector(2 downto 0);
  signal evsdardmsq : std_logic_vector(2 downto 0);
begin
  gnfc : entity work.tbqnplg
    port map (trqbenk => evsdardmsq);
  nckb : entity work.tbqnplg
    port map (trqbenk => sk);
  nxzozgavsb : entity work.tbqnplg
    port map (trqbenk => ymrczfzi);
  
  -- Multi-driven assignments
  evsdardmsq <= evsdardmsq;
  fvtmvwzix <= 'L';
  ymrczfzi <= evsdardmsq;
end cwmmmilmu;



-- Seed after: 12873625992075318831,13336116871805595947
