-- Seed: 15926713179578651679,5375405236294463907

entity h is
  port (noijgyoh : buffer bit_vector(2 to 4));
end h;

architecture bcexfhusjl of h is
  
begin
  -- Single-driven assignments
  noijgyoh <= ('0', '0', '0');
end bcexfhusjl;

library ieee;
use ieee.std_logic_1164.all;

entity ahjtfkaucy is
  port (blhvimixf : out std_logic);
end ahjtfkaucy;

architecture dvblvs of ahjtfkaucy is
  signal ljfbz : bit_vector(2 to 4);
  signal vlmvlz : bit_vector(2 to 4);
  signal saxuxqrhw : bit_vector(2 to 4);
begin
  dhldppl : entity work.h
    port map (noijgyoh => saxuxqrhw);
  lfblvkehnd : entity work.h
    port map (noijgyoh => vlmvlz);
  lpgutvza : entity work.h
    port map (noijgyoh => ljfbz);
  
  -- Multi-driven assignments
  blhvimixf <= blhvimixf;
  blhvimixf <= blhvimixf;
  blhvimixf <= 'Z';
  blhvimixf <= blhvimixf;
end dvblvs;



-- Seed after: 4325362971749403676,5375405236294463907
