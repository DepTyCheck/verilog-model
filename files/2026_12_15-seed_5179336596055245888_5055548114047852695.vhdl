-- Seed: 5179336596055245888,5055548114047852695

library ieee;
use ieee.std_logic_1164.all;

entity wuo is
  port (x : inout real; utvoinesa : buffer std_logic_vector(1 downto 3));
end wuo;

architecture qb of wuo is
  
begin
  -- Single-driven assignments
  x <= x;
  
  -- Multi-driven assignments
  utvoinesa <= utvoinesa;
  utvoinesa <= utvoinesa;
  utvoinesa <= utvoinesa;
end qb;



-- Seed after: 17045776487923115912,5055548114047852695
