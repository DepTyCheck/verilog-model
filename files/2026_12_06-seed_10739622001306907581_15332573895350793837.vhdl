-- Seed: 10739622001306907581,15332573895350793837

library ieee;
use ieee.std_logic_1164.all;

entity bkrga is
  port (dtrx : in std_logic_vector(2 downto 0); jrssan : buffer std_logic_vector(1 to 3); o : buffer real; wtjoigo : in boolean_vector(0 downto 0));
end bkrga;

architecture m of bkrga is
  
begin
  -- Single-driven assignments
  o <= o;
  
  -- Multi-driven assignments
  jrssan <= ('0', 'U', 'L');
  jrssan <= ('Z', 'Z', 'H');
  jrssan <= "1WL";
end m;



-- Seed after: 178140744297074023,15332573895350793837
