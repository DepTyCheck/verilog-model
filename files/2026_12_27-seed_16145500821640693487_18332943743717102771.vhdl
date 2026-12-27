-- Seed: 16145500821640693487,18332943743717102771

library ieee;
use ieee.std_logic_1164.all;

entity tfwrv is
  port (y : out bit; hr : inout std_logic_vector(1 to 1));
end tfwrv;

architecture lwsw of tfwrv is
  
begin
  -- Single-driven assignments
  y <= '1';
  
  -- Multi-driven assignments
  hr <= "W";
end lwsw;



-- Seed after: 6980232986252469087,18332943743717102771
