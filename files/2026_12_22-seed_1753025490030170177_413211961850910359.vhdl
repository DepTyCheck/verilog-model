-- Seed: 1753025490030170177,413211961850910359

library ieee;
use ieee.std_logic_1164.all;

entity ytp is
  port (bmmk : inout integer; dvuysm : out std_logic_vector(2 downto 0));
end ytp;

architecture mpi of ytp is
  
begin
  -- Single-driven assignments
  bmmk <= bmmk;
  
  -- Multi-driven assignments
  dvuysm <= dvuysm;
  dvuysm <= ('L', 'Z', '0');
  dvuysm <= ('Z', 'U', 'X');
  dvuysm <= dvuysm;
end mpi;



-- Seed after: 784925606517438422,413211961850910359
