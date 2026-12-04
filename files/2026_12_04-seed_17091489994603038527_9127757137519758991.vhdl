-- Seed: 17091489994603038527,9127757137519758991

library ieee;
use ieee.std_logic_1164.all;

entity elsek is
  port (f : in std_logic_vector(4 downto 4));
end elsek;

architecture b of elsek is
  
begin
  
end b;

entity qakwcsvuox is
  port (gzdu : out real_vector(1 downto 0));
end qakwcsvuox;

library ieee;
use ieee.std_logic_1164.all;

architecture z of qakwcsvuox is
  signal orpkvseyqa : std_logic_vector(4 downto 4);
begin
  cktdvnmuy : entity work.elsek
    port map (f => orpkvseyqa);
  
  -- Single-driven assignments
  gzdu <= (16#8C.7_F_3_5_2#, 12412.32);
  
  -- Multi-driven assignments
  orpkvseyqa <= "L";
  orpkvseyqa <= orpkvseyqa;
  orpkvseyqa <= "X";
end z;

library ieee;
use ieee.std_logic_1164.all;

entity f is
  port (jnfvt : inout std_logic_vector(0 downto 3));
end f;

library ieee;
use ieee.std_logic_1164.all;

architecture qwhmm of f is
  signal vrihox : real_vector(1 downto 0);
  signal e : std_logic_vector(4 downto 4);
  signal dzimtxyqgt : real_vector(1 downto 0);
begin
  nji : entity work.qakwcsvuox
    port map (gzdu => dzimtxyqgt);
  jai : entity work.elsek
    port map (f => e);
  jfoiokpuo : entity work.elsek
    port map (f => e);
  il : entity work.qakwcsvuox
    port map (gzdu => vrihox);
  
  -- Multi-driven assignments
  jnfvt <= jnfvt;
end qwhmm;



-- Seed after: 4953604912380687140,9127757137519758991
