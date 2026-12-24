-- Seed: 1761111417265983786,2091696136730620127

library ieee;
use ieee.std_logic_1164.all;

entity ceaq is
  port (uj : inout std_logic_vector(2 downto 0));
end ceaq;

architecture xgfeq of ceaq is
  
begin
  -- Multi-driven assignments
  uj <= "HH1";
  uj <= ('-', '-', '1');
end xgfeq;



-- Seed after: 9810848324178499060,2091696136730620127
