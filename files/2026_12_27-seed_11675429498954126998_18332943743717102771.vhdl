-- Seed: 11675429498954126998,18332943743717102771

library ieee;
use ieee.std_logic_1164.all;

entity cx is
  port (r : inout std_logic_vector(2 downto 1); jf : linkage std_logic_vector(4 downto 3));
end cx;

architecture f of cx is
  
begin
  -- Multi-driven assignments
  r <= r;
  r <= "UU";
  r <= r;
  r <= r;
end f;

library ieee;
use ieee.std_logic_1164.all;

entity qytdno is
  port (wqurozmkj : in std_logic);
end qytdno;

library ieee;
use ieee.std_logic_1164.all;

architecture vmjna of qytdno is
  signal gk : std_logic_vector(4 downto 3);
  signal hw : std_logic_vector(2 downto 1);
  signal a : std_logic_vector(2 downto 1);
begin
  stcleuuhuu : entity work.cx
    port map (r => a, jf => hw);
  kbww : entity work.cx
    port map (r => hw, jf => gk);
  
  -- Multi-driven assignments
  a <= a;
  a <= ('1', '1');
  a <= a;
  gk <= ('-', 'L');
end vmjna;



-- Seed after: 12069389382931605578,18332943743717102771
