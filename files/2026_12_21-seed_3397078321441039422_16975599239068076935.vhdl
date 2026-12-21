-- Seed: 3397078321441039422,16975599239068076935

library ieee;
use ieee.std_logic_1164.all;

entity r is
  port (v : linkage real; alakewqyf : in std_logic; nsk : in real);
end r;

architecture yguazgy of r is
  
begin
  
end yguazgy;

entity xmpqyyhjyu is
  port (prh : linkage integer);
end xmpqyyhjyu;

library ieee;
use ieee.std_logic_1164.all;

architecture kxnge of xmpqyyhjyu is
  signal ysfrfoweq : std_logic;
  signal swcjshqte : real;
  signal vavz : real;
  signal nrbil : std_logic;
  signal uqzr : real;
begin
  lxojimyv : entity work.r
    port map (v => uqzr, alakewqyf => nrbil, nsk => vavz);
  thlxy : entity work.r
    port map (v => vavz, alakewqyf => nrbil, nsk => swcjshqte);
  vowxtmvja : entity work.r
    port map (v => swcjshqte, alakewqyf => ysfrfoweq, nsk => swcjshqte);
  
  -- Multi-driven assignments
  ysfrfoweq <= 'Z';
  ysfrfoweq <= nrbil;
end kxnge;

entity pupli is
  port (ssocbcwduv : linkage integer; cflllid : in time; zpcczsnxp : linkage boolean; sza : linkage integer);
end pupli;

library ieee;
use ieee.std_logic_1164.all;

architecture oqfbb of pupli is
  signal oesarvs : real;
  signal dur : std_logic;
  signal qsq : real;
  signal fzzdrjo : real;
  signal guznygbn : std_logic;
  signal pkxfp : real;
begin
  rpv : entity work.r
    port map (v => pkxfp, alakewqyf => guznygbn, nsk => fzzdrjo);
  j : entity work.r
    port map (v => qsq, alakewqyf => dur, nsk => oesarvs);
  hrws : entity work.r
    port map (v => fzzdrjo, alakewqyf => dur, nsk => pkxfp);
  d : entity work.r
    port map (v => oesarvs, alakewqyf => dur, nsk => qsq);
end oqfbb;



-- Seed after: 4747548127387051273,16975599239068076935
