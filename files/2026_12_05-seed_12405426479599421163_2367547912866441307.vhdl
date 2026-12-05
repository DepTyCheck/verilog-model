-- Seed: 12405426479599421163,2367547912866441307

library ieee;
use ieee.std_logic_1164.all;

entity kalhvlai is
  port (rsajik : inout boolean; uxk : inout std_logic_vector(0 to 4));
end kalhvlai;

architecture l of kalhvlai is
  
begin
  -- Single-driven assignments
  rsajik <= rsajik;
  
  -- Multi-driven assignments
  uxk <= uxk;
  uxk <= ('W', 'X', 'U', 'U', '1');
end l;



-- Seed after: 9702499192726167659,2367547912866441307
