-- Seed: 3861235460282871080,18332943743717102771

library ieee;
use ieee.std_logic_1164.all;

entity pe is
  port (wjcivr : buffer std_logic; n : buffer bit; xfl : out bit);
end pe;

architecture tkeqw of pe is
  
begin
  -- Single-driven assignments
  xfl <= n;
  n <= xfl;
  
  -- Multi-driven assignments
  wjcivr <= wjcivr;
  wjcivr <= wjcivr;
  wjcivr <= 'L';
end tkeqw;



-- Seed after: 6109272468938047358,18332943743717102771
