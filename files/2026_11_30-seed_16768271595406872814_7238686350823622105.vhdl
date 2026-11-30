-- Seed: 16768271595406872814,7238686350823622105

library ieee;
use ieee.std_logic_1164.all;

entity fhioxig is
  port (gb : out std_logic);
end fhioxig;

architecture af of fhioxig is
  
begin
  -- Multi-driven assignments
  gb <= '0';
  gb <= gb;
  gb <= '0';
  gb <= 'W';
end af;

entity ygdpmwc is
  port (qvpbabai : inout severity_level; zbrut : buffer severity_level; ahjlxwzg : out integer);
end ygdpmwc;

library ieee;
use ieee.std_logic_1164.all;

architecture brxkso of ygdpmwc is
  signal uzy : std_logic;
  signal ob : std_logic;
begin
  zrvufov : entity work.fhioxig
    port map (gb => ob);
  azeshnzby : entity work.fhioxig
    port map (gb => uzy);
  
  -- Single-driven assignments
  ahjlxwzg <= 8#2#;
  zbrut <= zbrut;
  qvpbabai <= WARNING;
end brxkso;



-- Seed after: 11135212277714405426,7238686350823622105
