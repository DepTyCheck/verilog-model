-- Seed: 5170013957171433110,5146137579538277371

library ieee;
use ieee.std_logic_1164.all;

entity dk is
  port (wmlhkgt : out time; n : linkage time; cnbfqp : out real; jquvvrs : out std_logic);
end dk;

architecture iuhih of dk is
  
begin
  
end iuhih;

library ieee;
use ieee.std_logic_1164.all;

entity dn is
  port (bmlgyse : out severity_level; vxnjncywwh : buffer time; msalwq : linkage std_logic; u : inout character);
end dn;

library ieee;
use ieee.std_logic_1164.all;

architecture mrdrlnpcju of dn is
  signal elysv : std_logic;
  signal lcwgpkm : real;
  signal i : time;
  signal imicajjjo : std_logic;
  signal jxmeb : real;
  signal ybqagrszb : time;
  signal bm : time;
begin
  cijrvqoe : entity work.dk
    port map (wmlhkgt => bm, n => ybqagrszb, cnbfqp => jxmeb, jquvvrs => imicajjjo);
  jvrqgfd : entity work.dk
    port map (wmlhkgt => i, n => vxnjncywwh, cnbfqp => lcwgpkm, jquvvrs => elysv);
end mrdrlnpcju;

entity dgut is
  port (vawup : out time_vector(4 downto 0); xnj : buffer integer);
end dgut;

library ieee;
use ieee.std_logic_1164.all;

architecture wzlxjskl of dgut is
  signal syedx : std_logic;
  signal se : real;
  signal eibnememe : time;
  signal aywuaic : time;
  signal kaqnt : character;
  signal mplgjxmbu : time;
  signal huc : severity_level;
  signal cjv : real;
  signal jtq : time;
  signal syv : time;
  signal sleqo : std_logic;
  signal obapwd : real;
  signal kxqmgfe : time;
  signal xm : time;
begin
  qhplqqn : entity work.dk
    port map (wmlhkgt => xm, n => kxqmgfe, cnbfqp => obapwd, jquvvrs => sleqo);
  xklxb : entity work.dk
    port map (wmlhkgt => syv, n => jtq, cnbfqp => cjv, jquvvrs => sleqo);
  tipmx : entity work.dn
    port map (bmlgyse => huc, vxnjncywwh => mplgjxmbu, msalwq => sleqo, u => kaqnt);
  xozxm : entity work.dk
    port map (wmlhkgt => aywuaic, n => eibnememe, cnbfqp => se, jquvvrs => syedx);
  
  -- Single-driven assignments
  xnj <= xnj;
  vawup <= (8#7# fs, 3 min, 16#4408.D# ns, 2#0_1_0# ps, 4 sec);
  
  -- Multi-driven assignments
  sleqo <= syedx;
end wzlxjskl;



-- Seed after: 16639572413490602708,5146137579538277371
