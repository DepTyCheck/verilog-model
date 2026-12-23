-- Seed: 1050575993241631911,4264563900916752515

library ieee;
use ieee.std_logic_1164.all;

entity wlqc is
  port (uirn : out std_logic_vector(1 to 4); blxdpnl : out integer; kbciyhgs : buffer std_logic_vector(4 downto 0));
end wlqc;

architecture q of wlqc is
  
begin
  -- Multi-driven assignments
  kbciyhgs <= ('H', 'H', 'Z', 'W', 'H');
end q;

library ieee;
use ieee.std_logic_1164.all;

entity tpofm is
  port (n : in time; qevgntq : linkage std_logic);
end tpofm;

library ieee;
use ieee.std_logic_1164.all;

architecture aj of tpofm is
  signal onvmg : std_logic_vector(4 downto 0);
  signal yozhcfspf : integer;
  signal pkcqgxwziu : std_logic_vector(4 downto 0);
  signal kr : integer;
  signal icyfwjfyyb : std_logic_vector(1 to 4);
begin
  cg : entity work.wlqc
    port map (uirn => icyfwjfyyb, blxdpnl => kr, kbciyhgs => pkcqgxwziu);
  ndelscvz : entity work.wlqc
    port map (uirn => icyfwjfyyb, blxdpnl => yozhcfspf, kbciyhgs => onvmg);
  
  -- Multi-driven assignments
  icyfwjfyyb <= icyfwjfyyb;
  onvmg <= "WZ-ZZ";
  icyfwjfyyb <= icyfwjfyyb;
  icyfwjfyyb <= "WUH0";
end aj;



-- Seed after: 16105779400225802769,4264563900916752515
