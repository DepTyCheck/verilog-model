-- Seed: 6191602453810263323,18332943743717102771

entity h is
  port (jlzusvp : buffer string(2 to 1); born : in boolean_vector(1 downto 0));
end h;

architecture dehcgkco of h is
  
begin
  -- Single-driven assignments
  jlzusvp <= "";
end dehcgkco;

library ieee;
use ieee.std_logic_1164.all;

entity bdb is
  port (fl : inout time; eew : inout std_logic; scpcxlqcpy : in std_logic; hglbaotm : linkage std_logic_vector(2 to 1));
end bdb;

architecture ch of bdb is
  signal jwtjotmw : string(2 to 1);
  signal wy : string(2 to 1);
  signal pbf : boolean_vector(1 downto 0);
  signal guhinxi : string(2 to 1);
begin
  ticmjm : entity work.h
    port map (jlzusvp => guhinxi, born => pbf);
  snxxixw : entity work.h
    port map (jlzusvp => wy, born => pbf);
  naixgi : entity work.h
    port map (jlzusvp => jwtjotmw, born => pbf);
  
  -- Single-driven assignments
  fl <= fl;
  
  -- Multi-driven assignments
  eew <= 'L';
end ch;



-- Seed after: 11215209842015566785,18332943743717102771
