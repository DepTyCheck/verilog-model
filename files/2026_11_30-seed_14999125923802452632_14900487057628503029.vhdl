-- Seed: 14999125923802452632,14900487057628503029

library ieee;
use ieee.std_logic_1164.all;

entity jyifh is
  port (fuiumo : inout integer; bmbyyzhb : buffer std_logic_vector(0 to 2));
end jyifh;

architecture ki of jyifh is
  
begin
  -- Multi-driven assignments
  bmbyyzhb <= ('-', 'X', '-');
  bmbyyzhb <= ('H', '-', '-');
  bmbyyzhb <= bmbyyzhb;
  bmbyyzhb <= "W-0";
end ki;



-- Seed after: 1134895583075639011,14900487057628503029
