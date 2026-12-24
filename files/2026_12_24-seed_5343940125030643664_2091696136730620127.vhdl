-- Seed: 5343940125030643664,2091696136730620127

library ieee;
use ieee.std_logic_1164.all;

entity nb is
  port (vi : linkage std_logic; tbdx : linkage std_logic_vector(0 downto 0); qoesm : buffer std_logic_vector(4 to 3); u : inout integer);
end nb;

architecture dcih of nb is
  
begin
  -- Single-driven assignments
  u <= 8#2573#;
  
  -- Multi-driven assignments
  qoesm <= "";
  qoesm <= qoesm;
  qoesm <= qoesm;
  qoesm <= "";
end dcih;



-- Seed after: 16667740354295652326,2091696136730620127
