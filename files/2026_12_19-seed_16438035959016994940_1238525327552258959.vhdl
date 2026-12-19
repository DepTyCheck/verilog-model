-- Seed: 16438035959016994940,1238525327552258959

library ieee;
use ieee.std_logic_1164.all;

entity zbd is
  port (pcnpu : out std_logic_vector(1 downto 4));
end zbd;

architecture daq of zbd is
  
begin
  -- Multi-driven assignments
  pcnpu <= (others => '0');
  pcnpu <= "";
  pcnpu <= (others => '0');
  pcnpu <= pcnpu;
end daq;



-- Seed after: 1021946492324901704,1238525327552258959
