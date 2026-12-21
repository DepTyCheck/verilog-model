-- Seed: 18332533477442631424,16975599239068076935

library ieee;
use ieee.std_logic_1164.all;

entity wyrb is
  port (rgmi : buffer std_logic);
end wyrb;

architecture hd of wyrb is
  
begin
  -- Multi-driven assignments
  rgmi <= 'W';
  rgmi <= rgmi;
  rgmi <= rgmi;
  rgmi <= '0';
end hd;



-- Seed after: 1171459322265274095,16975599239068076935
