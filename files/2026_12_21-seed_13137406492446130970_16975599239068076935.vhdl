-- Seed: 13137406492446130970,16975599239068076935

library ieee;
use ieee.std_logic_1164.all;

entity pknih is
  port (b : inout integer; mciro : buffer std_logic_vector(4 downto 2));
end pknih;

architecture vztl of pknih is
  
begin
  -- Single-driven assignments
  b <= 8#5_4#;
  
  -- Multi-driven assignments
  mciro <= ('1', 'U', 'Z');
  mciro <= mciro;
end vztl;



-- Seed after: 11050294186413568925,16975599239068076935
