-- Seed: 953311179196423754,17697310114287463407

library ieee;
use ieee.std_logic_1164.all;

entity xbv is
  port (xtai : out std_logic; vypgdicz : buffer std_logic_vector(3 to 2));
end xbv;

architecture i of xbv is
  
begin
  -- Multi-driven assignments
  xtai <= 'H';
end i;



-- Seed after: 6550364298879288084,17697310114287463407
