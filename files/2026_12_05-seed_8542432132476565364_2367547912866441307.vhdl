-- Seed: 8542432132476565364,2367547912866441307

entity fmsqtemtpu is
  port (lkjxnt : inout boolean);
end fmsqtemtpu;

architecture w of fmsqtemtpu is
  
begin
  -- Single-driven assignments
  lkjxnt <= TRUE;
end w;

entity tk is
  port (yqybylry : linkage real);
end tk;

architecture jnt of tk is
  signal ml : boolean;
begin
  zssonej : entity work.fmsqtemtpu
    port map (lkjxnt => ml);
end jnt;

library ieee;
use ieee.std_logic_1164.all;

entity npuxy is
  port (jlmwjd : inout integer; sanqmwqb : buffer std_logic_vector(0 downto 1));
end npuxy;

architecture oprdzv of npuxy is
  signal qmgt : real;
  signal dgkwex : boolean;
  signal zxqcoieeda : boolean;
begin
  thcc : entity work.fmsqtemtpu
    port map (lkjxnt => zxqcoieeda);
  gjl : entity work.fmsqtemtpu
    port map (lkjxnt => dgkwex);
  lyurs : entity work.tk
    port map (yqybylry => qmgt);
  
  -- Single-driven assignments
  jlmwjd <= 8#1_1_3_3#;
  
  -- Multi-driven assignments
  sanqmwqb <= sanqmwqb;
  sanqmwqb <= "";
end oprdzv;



-- Seed after: 3861695907081169213,2367547912866441307
