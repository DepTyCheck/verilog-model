-- Seed: 14562659429567725840,5146137579538277371

library ieee;
use ieee.std_logic_1164.all;

entity ijnm is
  port (dw : inout severity_level; lbadfrbv : out std_logic_vector(0 to 1); grb : in std_logic; jaaavjfekg : inout boolean_vector(2 to 0));
end ijnm;

architecture oks of ijnm is
  
begin
  -- Single-driven assignments
  jaaavjfekg <= jaaavjfekg;
  dw <= dw;
  
  -- Multi-driven assignments
  lbadfrbv <= lbadfrbv;
end oks;

library ieee;
use ieee.std_logic_1164.all;

entity w is
  port (jgkg : linkage integer; xvkiienyoi : inout std_logic; tro : out std_logic);
end w;

library ieee;
use ieee.std_logic_1164.all;

architecture qt of w is
  signal joxcmvj : boolean_vector(2 to 0);
  signal v : std_logic;
  signal oijosafdhm : severity_level;
  signal blnhe : boolean_vector(2 to 0);
  signal mepmfgxbt : std_logic_vector(0 to 1);
  signal iegpildfa : severity_level;
  signal ndzrmzt : boolean_vector(2 to 0);
  signal crry : std_logic;
  signal mqfrfsla : std_logic_vector(0 to 1);
  signal l : severity_level;
begin
  ji : entity work.ijnm
    port map (dw => l, lbadfrbv => mqfrfsla, grb => crry, jaaavjfekg => ndzrmzt);
  rf : entity work.ijnm
    port map (dw => iegpildfa, lbadfrbv => mepmfgxbt, grb => tro, jaaavjfekg => blnhe);
  b : entity work.ijnm
    port map (dw => oijosafdhm, lbadfrbv => mqfrfsla, grb => v, jaaavjfekg => joxcmvj);
  
  -- Multi-driven assignments
  xvkiienyoi <= 'Z';
  mepmfgxbt <= mqfrfsla;
  mqfrfsla <= "LZ";
end qt;



-- Seed after: 16483903955052349537,5146137579538277371
