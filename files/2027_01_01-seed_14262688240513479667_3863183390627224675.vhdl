-- Seed: 14262688240513479667,3863183390627224675

library ieee;
use ieee.std_logic_1164.all;

entity khi is
  port (ovrefz : out bit_vector(2 downto 4); bsfbm : buffer std_logic_vector(0 to 2));
end khi;

architecture pn of khi is
  
begin
  -- Multi-driven assignments
  bsfbm <= bsfbm;
  bsfbm <= "HZX";
  bsfbm <= bsfbm;
end pn;

entity xjz is
  port (qxtcopjsi : buffer time; kwxy : linkage time_vector(0 downto 1); ibgygeji : linkage bit_vector(1 to 3));
end xjz;

library ieee;
use ieee.std_logic_1164.all;

architecture ujvljzb of xjz is
  signal qtyif : bit_vector(2 downto 4);
  signal mnlll : bit_vector(2 downto 4);
  signal ltqielyg : bit_vector(2 downto 4);
  signal dfgl : std_logic_vector(0 to 2);
  signal orccg : bit_vector(2 downto 4);
begin
  ypxuqpgps : entity work.khi
    port map (ovrefz => orccg, bsfbm => dfgl);
  dvnqwtw : entity work.khi
    port map (ovrefz => ltqielyg, bsfbm => dfgl);
  jnxjvyxzl : entity work.khi
    port map (ovrefz => mnlll, bsfbm => dfgl);
  tzf : entity work.khi
    port map (ovrefz => qtyif, bsfbm => dfgl);
  
  -- Single-driven assignments
  qxtcopjsi <= qxtcopjsi;
  
  -- Multi-driven assignments
  dfgl <= ('1', '-', '0');
end ujvljzb;



-- Seed after: 2928734036325012500,3863183390627224675
