-- Seed: 13992280753231196705,10850445930471280403

library ieee;
use ieee.std_logic_1164.all;

entity hawk is
  port (wpnxwe : out std_logic_vector(0 to 4));
end hawk;

architecture cbmt of hawk is
  
begin
  -- Multi-driven assignments
  wpnxwe <= wpnxwe;
  wpnxwe <= wpnxwe;
end cbmt;

library ieee;
use ieee.std_logic_1164.all;

entity yncn is
  port (te : inout std_logic; iggzio : in time_vector(2 to 1); lvfbw : out real);
end yncn;

library ieee;
use ieee.std_logic_1164.all;

architecture jtzpzzzj of yncn is
  signal mjefsqzza : std_logic_vector(0 to 4);
  signal vnvtvmgym : std_logic_vector(0 to 4);
  signal mysllbwkw : std_logic_vector(0 to 4);
begin
  xqgukzu : entity work.hawk
    port map (wpnxwe => mysllbwkw);
  lppkkjb : entity work.hawk
    port map (wpnxwe => mysllbwkw);
  k : entity work.hawk
    port map (wpnxwe => vnvtvmgym);
  kvvfeey : entity work.hawk
    port map (wpnxwe => mjefsqzza);
  
  -- Multi-driven assignments
  te <= te;
end jtzpzzzj;

library ieee;
use ieee.std_logic_1164.all;

entity nl is
  port (df : out real_vector(1 to 2); ab : in std_logic_vector(1 to 3); rrx : inout boolean);
end nl;

library ieee;
use ieee.std_logic_1164.all;

architecture xirrjogy of nl is
  signal leexvuvmjs : real;
  signal jumoktert : time_vector(2 to 1);
  signal iarencwtmj : std_logic;
  signal qxrhzs : std_logic_vector(0 to 4);
begin
  e : entity work.hawk
    port map (wpnxwe => qxrhzs);
  jqeaq : entity work.yncn
    port map (te => iarencwtmj, iggzio => jumoktert, lvfbw => leexvuvmjs);
  ty : entity work.hawk
    port map (wpnxwe => qxrhzs);
  
  -- Single-driven assignments
  rrx <= rrx;
  df <= df;
  jumoktert <= jumoktert;
  
  -- Multi-driven assignments
  qxrhzs <= ('X', '1', 'Z', 'Z', 'Z');
  qxrhzs <= qxrhzs;
end xirrjogy;



-- Seed after: 8092637671589281080,10850445930471280403
