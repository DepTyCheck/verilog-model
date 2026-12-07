-- Seed: 1355635057476639733,7483803100266808925

library ieee;
use ieee.std_logic_1164.all;

entity vef is
  port (rxantoq : buffer std_logic; j : out boolean);
end vef;

architecture pk of vef is
  
begin
  -- Single-driven assignments
  j <= j;
  
  -- Multi-driven assignments
  rxantoq <= rxantoq;
  rxantoq <= 'H';
end pk;



-- Seed after: 9750479577597946562,7483803100266808925
