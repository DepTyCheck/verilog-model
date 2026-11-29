-- Seed: 14695510883602953689,13336116871805595947

library ieee;
use ieee.std_logic_1164.all;

entity llr is
  port (bwcumwt : buffer std_logic; ehbt : in boolean; bo : out time);
end llr;

architecture gxa of llr is
  
begin
  -- Single-driven assignments
  bo <= 0_0.0_4_1_3 ms;
  
  -- Multi-driven assignments
  bwcumwt <= '-';
  bwcumwt <= bwcumwt;
end gxa;



-- Seed after: 7344431616257325080,13336116871805595947
