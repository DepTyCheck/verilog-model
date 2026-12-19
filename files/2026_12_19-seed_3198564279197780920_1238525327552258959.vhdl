-- Seed: 3198564279197780920,1238525327552258959

library ieee;
use ieee.std_logic_1164.all;

entity xggtau is
  port (p : out std_logic_vector(0 downto 2); zancdql : buffer std_logic);
end xggtau;

architecture rt of xggtau is
  
begin
  -- Multi-driven assignments
  zancdql <= 'L';
  zancdql <= 'U';
  p <= (others => '0');
end rt;



-- Seed after: 16472526253973045241,1238525327552258959
