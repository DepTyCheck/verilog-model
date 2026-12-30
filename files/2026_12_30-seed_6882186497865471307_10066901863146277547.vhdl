-- Seed: 6882186497865471307,10066901863146277547

library ieee;
use ieee.std_logic_1164.all;

entity fvp is
  port (t : in real; a : inout character; p : out integer_vector(0 downto 0); e : out std_logic_vector(3 downto 1));
end fvp;

architecture f of fvp is
  
begin
  -- Single-driven assignments
  p <= (others => 0);
  
  -- Multi-driven assignments
  e <= "1U0";
  e <= ('W', 'U', 'L');
end f;



-- Seed after: 1505671002586672197,10066901863146277547
