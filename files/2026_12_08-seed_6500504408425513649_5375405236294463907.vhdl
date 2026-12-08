-- Seed: 6500504408425513649,5375405236294463907

library ieee;
use ieee.std_logic_1164.all;

entity nwqjoi is
  port (cftkeg : inout std_logic_vector(1 downto 1); dhhrwyu : buffer time; u : out real);
end nwqjoi;

architecture xkhkukhn of nwqjoi is
  
begin
  -- Single-driven assignments
  u <= 4_0.2_2_0_3;
  dhhrwyu <= 2 min;
  
  -- Multi-driven assignments
  cftkeg <= "X";
  cftkeg <= cftkeg;
  cftkeg <= (others => 'U');
end xkhkukhn;

entity vk is
  port (creh : buffer time; mjroyaohqi : buffer real; z : linkage time; gnlktfkyo : out time);
end vk;

library ieee;
use ieee.std_logic_1164.all;

architecture prskrfu of vk is
  signal le : time;
  signal hd : std_logic_vector(1 downto 1);
  signal kenv : real;
  signal osknvony : std_logic_vector(1 downto 1);
  signal uuewsiizsx : real;
  signal oqwjtmy : real;
  signal swupmlvmcf : time;
  signal aenszmgh : std_logic_vector(1 downto 1);
begin
  iutn : entity work.nwqjoi
    port map (cftkeg => aenszmgh, dhhrwyu => swupmlvmcf, u => oqwjtmy);
  eh : entity work.nwqjoi
    port map (cftkeg => aenszmgh, dhhrwyu => creh, u => uuewsiizsx);
  zmmogfakcq : entity work.nwqjoi
    port map (cftkeg => osknvony, dhhrwyu => gnlktfkyo, u => kenv);
  zkmdupd : entity work.nwqjoi
    port map (cftkeg => hd, dhhrwyu => le, u => mjroyaohqi);
  
  -- Multi-driven assignments
  hd <= aenszmgh;
  aenszmgh <= (others => 'U');
  aenszmgh <= "-";
end prskrfu;



-- Seed after: 7062019140509639064,5375405236294463907
