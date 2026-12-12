-- Seed: 15196236559343913882,17111002878717095789

library ieee;
use ieee.std_logic_1164.all;

entity vs is
  port (bm : inout boolean; ymcw : inout std_logic_vector(3 downto 3));
end vs;

architecture c of vs is
  
begin
  -- Single-driven assignments
  bm <= TRUE;
  
  -- Multi-driven assignments
  ymcw <= "Z";
  ymcw <= (others => 'L');
  ymcw <= (others => '-');
  ymcw <= "W";
end c;



-- Seed after: 2396126922054197854,17111002878717095789
