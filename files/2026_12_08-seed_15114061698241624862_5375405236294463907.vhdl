-- Seed: 15114061698241624862,5375405236294463907

library ieee;
use ieee.std_logic_1164.all;

entity yicc is
  port (sw : buffer time; erx : buffer character; cvgoucsd : buffer std_logic_vector(2 downto 0));
end yicc;

architecture s of yicc is
  
begin
  -- Single-driven assignments
  sw <= sw;
  erx <= erx;
  
  -- Multi-driven assignments
  cvgoucsd <= cvgoucsd;
end s;



-- Seed after: 17758232968673964272,5375405236294463907
