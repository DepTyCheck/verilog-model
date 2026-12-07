-- Seed: 5935201996306785219,7483803100266808925

library ieee;
use ieee.std_logic_1164.all;

entity bywbmxki is
  port (vyliofh : buffer std_logic_vector(3 downto 0); lajnpodq : linkage integer);
end bywbmxki;

architecture ekbzuq of bywbmxki is
  
begin
  -- Multi-driven assignments
  vyliofh <= ('H', 'H', 'U', 'Z');
  vyliofh <= ('W', 'U', 'W', 'L');
  vyliofh <= ('-', '0', '1', 'W');
end ekbzuq;

entity qibet is
  port (u : inout integer; osqq : out character);
end qibet;

library ieee;
use ieee.std_logic_1164.all;

architecture fgwogtkgoj of qibet is
  signal mytdgpyyqu : integer;
  signal xz : std_logic_vector(3 downto 0);
  signal aryxalzmsz : std_logic_vector(3 downto 0);
begin
  ndgdcjzce : entity work.bywbmxki
    port map (vyliofh => aryxalzmsz, lajnpodq => u);
  bertmri : entity work.bywbmxki
    port map (vyliofh => xz, lajnpodq => mytdgpyyqu);
  
  -- Single-driven assignments
  osqq <= 'r';
  
  -- Multi-driven assignments
  aryxalzmsz <= aryxalzmsz;
end fgwogtkgoj;



-- Seed after: 352868824086666906,7483803100266808925
