-- Seed: 5953923017370397130,5146137579538277371

library ieee;
use ieee.std_logic_1164.all;

entity a is
  port (bvol : inout std_logic; v : inout std_logic_vector(2 to 2); el : linkage integer);
end a;

architecture dootls of a is
  
begin
  -- Multi-driven assignments
  bvol <= 'Z';
  v <= "-";
end dootls;

entity yld is
  port (bmerwpg : out integer; fzsb : linkage real; uxjphvp : linkage character);
end yld;

architecture alykxqwiks of yld is
  
begin
  -- Single-driven assignments
  bmerwpg <= bmerwpg;
end alykxqwiks;

entity gumm is
  port (ibszlonp : in real; gpeicnmkjc : linkage integer);
end gumm;

architecture huuimufz of gumm is
  
begin
  
end huuimufz;

library ieee;
use ieee.std_logic_1164.all;

entity upfym is
  port (u : in std_logic_vector(1 downto 0); uj : out time);
end upfym;

library ieee;
use ieee.std_logic_1164.all;

architecture oltmqd of upfym is
  signal ljocful : integer;
  signal bjuont : std_logic_vector(2 to 2);
  signal uoxolm : std_logic;
  signal url : character;
  signal eesqf : real;
  signal reertlx : integer;
begin
  nwchcgyip : entity work.yld
    port map (bmerwpg => reertlx, fzsb => eesqf, uxjphvp => url);
  cjkfed : entity work.a
    port map (bvol => uoxolm, v => bjuont, el => ljocful);
  
  -- Single-driven assignments
  uj <= 2#01.0_0# ps;
end oltmqd;



-- Seed after: 12557187544314799925,5146137579538277371
