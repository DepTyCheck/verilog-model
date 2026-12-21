-- Seed: 13069667191262051430,16975599239068076935

library ieee;
use ieee.std_logic_1164.all;

entity fvn is
  port (ruftp : buffer std_logic);
end fvn;

architecture hmdfiau of fvn is
  
begin
  -- Multi-driven assignments
  ruftp <= '0';
  ruftp <= ruftp;
  ruftp <= ruftp;
end hmdfiau;



-- Seed after: 8033418469026998175,16975599239068076935
