-- Seed: 12111888303805823693,413211961850910359

library ieee;
use ieee.std_logic_1164.all;

entity bd is
  port (l : inout std_logic_vector(4 downto 4); jakzrf : inout integer);
end bd;

architecture gurusjdn of bd is
  
begin
  -- Single-driven assignments
  jakzrf <= 16#7_5_1_7#;
  
  -- Multi-driven assignments
  l <= (others => 'W');
  l <= "U";
end gurusjdn;



-- Seed after: 16011819961824016472,413211961850910359
