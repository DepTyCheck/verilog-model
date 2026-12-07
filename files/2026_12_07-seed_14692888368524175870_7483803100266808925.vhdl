-- Seed: 14692888368524175870,7483803100266808925

library ieee;
use ieee.std_logic_1164.all;

entity wdfzipt is
  port (iotq : inout std_logic_vector(2 to 1); dd : inout real_vector(3 downto 1));
end wdfzipt;

architecture ywi of wdfzipt is
  
begin
  -- Single-driven assignments
  dd <= (8#2_5_1.0_5_1_4_5#, 16#9_F_B_B.5#, 4.04220);
  
  -- Multi-driven assignments
  iotq <= (others => '0');
end ywi;



-- Seed after: 11904305655505241347,7483803100266808925
