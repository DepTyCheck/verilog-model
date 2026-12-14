-- Seed: 3140950148592027718,6550258720498920545

library ieee;
use ieee.std_logic_1164.all;

entity venyuo is
  port (jzkxwwr : in integer_vector(4 to 4); dfadfll : in std_logic_vector(1 downto 0); n : inout integer);
end venyuo;

architecture s of venyuo is
  
begin
  -- Single-driven assignments
  n <= n;
end s;

library ieee;
use ieee.std_logic_1164.all;

entity avs is
  port (kfprfu : in std_logic_vector(3 downto 2); plyfawn : linkage real; n : buffer integer);
end avs;

library ieee;
use ieee.std_logic_1164.all;

architecture t of avs is
  signal agavg : integer;
  signal cflom : integer;
  signal pmbc : std_logic_vector(1 downto 0);
  signal ltps : integer_vector(4 to 4);
begin
  sybtn : entity work.venyuo
    port map (jzkxwwr => ltps, dfadfll => pmbc, n => cflom);
  ppxaqeouqv : entity work.venyuo
    port map (jzkxwwr => ltps, dfadfll => pmbc, n => agavg);
  cgsbhs : entity work.venyuo
    port map (jzkxwwr => ltps, dfadfll => kfprfu, n => n);
  
  -- Single-driven assignments
  ltps <= ltps;
  
  -- Multi-driven assignments
  pmbc <= "0W";
  pmbc <= ('H', 'W');
  pmbc <= "WZ";
  pmbc <= "HX";
end t;



-- Seed after: 10545422973513712918,6550258720498920545
