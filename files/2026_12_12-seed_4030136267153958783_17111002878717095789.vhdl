-- Seed: 4030136267153958783,17111002878717095789

library ieee;
use ieee.std_logic_1164.all;

entity vjbsc is
  port (lley : buffer std_logic_vector(1 to 2));
end vjbsc;

architecture v of vjbsc is
  
begin
  -- Multi-driven assignments
  lley <= lley;
  lley <= ('X', 'H');
  lley <= lley;
  lley <= lley;
end v;



-- Seed after: 18076558702991052957,17111002878717095789
