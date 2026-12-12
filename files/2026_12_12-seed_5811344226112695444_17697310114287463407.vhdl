-- Seed: 5811344226112695444,17697310114287463407

library ieee;
use ieee.std_logic_1164.all;

entity sdle is
  port (mohbe : inout std_logic; j : out integer);
end sdle;

architecture l of sdle is
  
begin
  -- Single-driven assignments
  j <= j;
  
  -- Multi-driven assignments
  mohbe <= 'U';
end l;



-- Seed after: 17716048405189602723,17697310114287463407
