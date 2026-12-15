-- Seed: 1218065152959361962,5055548114047852695

library ieee;
use ieee.std_logic_1164.all;

entity x is
  port (eauysyvv : in time; khxieczit : linkage bit; phauoiy : buffer time; vptua : buffer std_logic_vector(3 to 1));
end x;

architecture lpk of x is
  
begin
  -- Single-driven assignments
  phauoiy <= phauoiy;
  
  -- Multi-driven assignments
  vptua <= (others => '0');
  vptua <= vptua;
  vptua <= vptua;
end lpk;

library ieee;
use ieee.std_logic_1164.all;

entity vpukg is
  port (lxtrhnj : linkage time; knuej : out std_logic);
end vpukg;

library ieee;
use ieee.std_logic_1164.all;

architecture ah of vpukg is
  signal nmbowodbh : std_logic_vector(3 to 1);
  signal fszlhk : bit;
  signal oigvgqyydt : std_logic_vector(3 to 1);
  signal gjuvusq : time;
  signal m : bit;
  signal fmty : time;
begin
  umn : entity work.x
    port map (eauysyvv => fmty, khxieczit => m, phauoiy => gjuvusq, vptua => oigvgqyydt);
  b : entity work.x
    port map (eauysyvv => gjuvusq, khxieczit => fszlhk, phauoiy => fmty, vptua => nmbowodbh);
end ah;

library ieee;
use ieee.std_logic_1164.all;

entity hngfircyrr is
  port (ruhdsfjxl : linkage std_logic_vector(2 to 4); tqrhv : inout integer; lvhcqwevk : buffer std_logic; rquokzltwn : inout std_logic);
end hngfircyrr;

library ieee;
use ieee.std_logic_1164.all;

architecture lhw of hngfircyrr is
  signal ndmstavqul : bit;
  signal csqcjihc : std_logic_vector(3 to 1);
  signal sr : time;
  signal dskeyp : bit;
  signal mufntpi : time;
begin
  krf : entity work.x
    port map (eauysyvv => mufntpi, khxieczit => dskeyp, phauoiy => sr, vptua => csqcjihc);
  ynazdxatkg : entity work.x
    port map (eauysyvv => sr, khxieczit => ndmstavqul, phauoiy => mufntpi, vptua => csqcjihc);
  
  -- Single-driven assignments
  tqrhv <= 2#1_1_0_0_1#;
  
  -- Multi-driven assignments
  rquokzltwn <= 'Z';
  csqcjihc <= csqcjihc;
  rquokzltwn <= rquokzltwn;
end lhw;

library ieee;
use ieee.std_logic_1164.all;

entity y is
  port (mpipwncab : buffer std_logic);
end y;

architecture wyuxcn of y is
  
begin
  -- Multi-driven assignments
  mpipwncab <= mpipwncab;
end wyuxcn;



-- Seed after: 17834699850942125011,5055548114047852695
