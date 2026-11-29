-- Seed: 12796510343261858025,13336116871805595947

library ieee;
use ieee.std_logic_1164.all;

entity hzh is
  port (lre : in std_logic; dthifxeqn : out std_logic);
end hzh;

architecture tpm of hzh is
  
begin
  -- Multi-driven assignments
  dthifxeqn <= 'X';
  dthifxeqn <= 'U';
  dthifxeqn <= lre;
end tpm;



-- Seed after: 8758707740807884607,13336116871805595947
