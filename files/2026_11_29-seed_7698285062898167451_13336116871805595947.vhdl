-- Seed: 7698285062898167451,13336116871805595947

library ieee;
use ieee.std_logic_1164.all;

entity k is
  port (axw : inout std_logic_vector(0 downto 4); oqkvad : buffer integer);
end k;

architecture md of k is
  
begin
  -- Multi-driven assignments
  axw <= (others => '0');
  axw <= axw;
  axw <= (others => '0');
end md;



-- Seed after: 14373707903254091003,13336116871805595947
