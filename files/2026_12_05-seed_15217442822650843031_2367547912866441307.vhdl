-- Seed: 15217442822650843031,2367547912866441307

library ieee;
use ieee.std_logic_1164.all;

entity ir is
  port (qe : out std_logic; cbi : buffer integer);
end ir;

architecture dusbk of ir is
  
begin
  -- Single-driven assignments
  cbi <= cbi;
  
  -- Multi-driven assignments
  qe <= qe;
  qe <= qe;
  qe <= qe;
end dusbk;



-- Seed after: 8982569645675544986,2367547912866441307
