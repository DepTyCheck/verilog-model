-- Seed: 11311519200370986397,7483803100266808925

library ieee;
use ieee.std_logic_1164.all;

entity q is
  port (ixyigwb : inout std_logic; xmxxgef : out integer; wdqyodxe : inout std_logic; pousjnir : out severity_level);
end q;

architecture tjdbn of q is
  
begin
  -- Single-driven assignments
  pousjnir <= FAILURE;
  
  -- Multi-driven assignments
  ixyigwb <= wdqyodxe;
  wdqyodxe <= 'U';
end tjdbn;

library ieee;
use ieee.std_logic_1164.all;

entity qlvbj is
  port (mvkwsu : inout std_logic_vector(0 downto 0); mncvhlx : linkage std_logic_vector(2 to 2); djekypvtzw : in real);
end qlvbj;

library ieee;
use ieee.std_logic_1164.all;

architecture cjoeg of qlvbj is
  signal xrnpddxzcq : severity_level;
  signal pcygadkxpo : std_logic;
  signal kgvgpihuma : integer;
  signal vnd : severity_level;
  signal v : integer;
  signal fhbdxyjrt : severity_level;
  signal obw : std_logic;
  signal fqv : integer;
  signal akth : std_logic;
begin
  ujxaqzbojj : entity work.q
    port map (ixyigwb => akth, xmxxgef => fqv, wdqyodxe => obw, pousjnir => fhbdxyjrt);
  aqkedzcn : entity work.q
    port map (ixyigwb => akth, xmxxgef => v, wdqyodxe => akth, pousjnir => vnd);
  i : entity work.q
    port map (ixyigwb => akth, xmxxgef => kgvgpihuma, wdqyodxe => pcygadkxpo, pousjnir => xrnpddxzcq);
  
  -- Multi-driven assignments
  akth <= pcygadkxpo;
end cjoeg;



-- Seed after: 1211500706278388016,7483803100266808925
