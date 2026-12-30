-- Seed: 10414325675593117917,10066901863146277547

library ieee;
use ieee.std_logic_1164.all;

entity si is
  port (ejb : inout std_logic_vector(4 downto 1));
end si;

architecture kts of si is
  
begin
  -- Multi-driven assignments
  ejb <= "LL01";
  ejb <= ('Z', 'W', 'L', 'X');
  ejb <= ejb;
end kts;



-- Seed after: 10201201354476480258,10066901863146277547
