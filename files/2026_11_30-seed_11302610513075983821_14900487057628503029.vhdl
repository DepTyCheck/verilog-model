-- Seed: 11302610513075983821,14900487057628503029

library ieee;
use ieee.std_logic_1164.all;

entity e is
  port (jpukbouyx : out boolean; chsdevn : out integer; bzophnesv : buffer std_logic_vector(2 downto 1));
end e;

architecture ohbi of e is
  
begin
  -- Single-driven assignments
  chsdevn <= 33112;
  jpukbouyx <= TRUE;
  
  -- Multi-driven assignments
  bzophnesv <= ('W', '-');
  bzophnesv <= bzophnesv;
  bzophnesv <= "WU";
end ohbi;



-- Seed after: 15464868138448145167,14900487057628503029
