-- Seed: 9773290009323356151,5055548114047852695

library ieee;
use ieee.std_logic_1164.all;

entity eamwd is
  port (gtv : inout std_logic_vector(2 to 3));
end eamwd;

architecture wqa of eamwd is
  
begin
  -- Multi-driven assignments
  gtv <= "WU";
  gtv <= ('W', '1');
  gtv <= ('0', '0');
  gtv <= gtv;
end wqa;



-- Seed after: 13666485081354992647,5055548114047852695
