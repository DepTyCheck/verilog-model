-- Seed: 13506421610074489201,5146137579538277371

library ieee;
use ieee.std_logic_1164.all;

entity tw is
  port (kcso : buffer integer; mtqeu : linkage real_vector(0 to 0); nn : inout std_logic_vector(4 downto 3); fid : buffer time);
end tw;

architecture bn of tw is
  
begin
  -- Single-driven assignments
  fid <= 2#11# fs;
  kcso <= kcso;
  
  -- Multi-driven assignments
  nn <= nn;
end bn;



-- Seed after: 17609451412344389635,5146137579538277371
