-- Seed: 8357755621221141055,11247572906553390835

library ieee;
use ieee.std_logic_1164.all;

entity ccl is
  port (wn : out std_logic_vector(0 to 4); bybpxty : out boolean_vector(1 downto 4); dpx : linkage std_logic_vector(3 to 2); ixfvdbp : out time);
end ccl;

architecture pm of ccl is
  
begin
  -- Single-driven assignments
  bybpxty <= bybpxty;
  ixfvdbp <= ixfvdbp;
  
  -- Multi-driven assignments
  wn <= ('0', 'W', '1', 'U', 'W');
end pm;



-- Seed after: 5561238283607524705,11247572906553390835
