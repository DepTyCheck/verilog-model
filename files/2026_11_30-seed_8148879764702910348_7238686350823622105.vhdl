-- Seed: 8148879764702910348,7238686350823622105

library ieee;
use ieee.std_logic_1164.all;

entity gmv is
  port (s : buffer std_logic_vector(2 to 1));
end gmv;

architecture lgb of gmv is
  
begin
  -- Multi-driven assignments
  s <= (others => '0');
  s <= "";
end lgb;



-- Seed after: 18014068141547224037,7238686350823622105
