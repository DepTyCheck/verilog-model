-- Seed: 16025953057231560996,2259663154338362583

library ieee;
use ieee.std_logic_1164.all;

entity l is
  port (dka : buffer std_logic_vector(2 downto 4); twotyvwp : buffer integer);
end l;

architecture wmd of l is
  
begin
  -- Single-driven assignments
  twotyvwp <= twotyvwp;
  
  -- Multi-driven assignments
  dka <= (others => '0');
  dka <= (others => '0');
  dka <= dka;
  dka <= dka;
end wmd;

entity el is
  port (onl : linkage string(1 to 5));
end el;

library ieee;
use ieee.std_logic_1164.all;

architecture tomkptmwq of el is
  signal qizs : integer;
  signal ynds : integer;
  signal i : std_logic_vector(2 downto 4);
begin
  eyppzn : entity work.l
    port map (dka => i, twotyvwp => ynds);
  h : entity work.l
    port map (dka => i, twotyvwp => qizs);
  
  -- Multi-driven assignments
  i <= i;
end tomkptmwq;



-- Seed after: 4576450027001772177,2259663154338362583
