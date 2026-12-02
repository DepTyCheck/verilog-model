-- Seed: 16444214542679006938,2259663154338362583

library ieee;
use ieee.std_logic_1164.all;

entity z is
  port (tgo : buffer std_logic);
end z;

architecture zvqmcmp of z is
  
begin
  -- Multi-driven assignments
  tgo <= 'H';
  tgo <= tgo;
end zvqmcmp;



-- Seed after: 7183045691189737154,2259663154338362583
