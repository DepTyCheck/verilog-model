-- Seed: 2112834355885134460,5375405236294463907

library ieee;
use ieee.std_logic_1164.all;

entity rhb is
  port (x : inout std_logic);
end rhb;

architecture ht of rhb is
  
begin
  -- Multi-driven assignments
  x <= '0';
  x <= '0';
  x <= x;
  x <= x;
end ht;



-- Seed after: 11250273861573982719,5375405236294463907
