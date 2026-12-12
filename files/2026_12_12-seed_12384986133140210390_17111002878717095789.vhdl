-- Seed: 12384986133140210390,17111002878717095789

library ieee;
use ieee.std_logic_1164.all;

entity fzldn is
  port (fhu : buffer std_logic; dlbyfln : in time; dc : in boolean_vector(0 to 1));
end fzldn;

architecture qfu of fzldn is
  
begin
  -- Multi-driven assignments
  fhu <= fhu;
  fhu <= '-';
  fhu <= fhu;
end qfu;



-- Seed after: 2391514713972018050,17111002878717095789
