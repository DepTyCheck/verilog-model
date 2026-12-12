-- Seed: 6442715292568124403,17111002878717095789

library ieee;
use ieee.std_logic_1164.all;

entity occjm is
  port (fak : buffer std_logic_vector(2 downto 2));
end occjm;

architecture tot of occjm is
  
begin
  -- Multi-driven assignments
  fak <= fak;
  fak <= fak;
  fak <= fak;
  fak <= (others => 'H');
end tot;



-- Seed after: 5490591099608733014,17111002878717095789
