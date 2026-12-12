-- Seed: 14455210206265819459,17697310114287463407

library ieee;
use ieee.std_logic_1164.all;

entity rvc is
  port (bbnz : in std_logic; zivr : buffer time_vector(4 downto 1); crr : buffer std_logic);
end rvc;

architecture qmpgoowm of rvc is
  
begin
  -- Single-driven assignments
  zivr <= (2.4 fs, 3_1_2.1_3_1_1 ms, 4_2 fs, 16#AC6C.48C# ns);
  
  -- Multi-driven assignments
  crr <= '-';
end qmpgoowm;



-- Seed after: 4763971527306782052,17697310114287463407
