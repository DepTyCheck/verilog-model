-- Seed: 13821397395637996497,2091696136730620127

library ieee;
use ieee.std_logic_1164.all;

entity saf is
  port (ylv : inout std_logic; sps : in time; psnfsxt : buffer std_logic);
end saf;

architecture rmc of saf is
  
begin
  -- Multi-driven assignments
  psnfsxt <= ylv;
  psnfsxt <= 'X';
end rmc;



-- Seed after: 1939944641517029192,2091696136730620127
