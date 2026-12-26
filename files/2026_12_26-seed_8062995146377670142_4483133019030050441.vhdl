-- Seed: 8062995146377670142,4483133019030050441

library ieee;
use ieee.std_logic_1164.all;

entity vakmpa is
  port (tcmz : linkage std_logic_vector(3 to 1));
end vakmpa;

architecture lehv of vakmpa is
  
begin
  
end lehv;

library ieee;
use ieee.std_logic_1164.all;

entity b is
  port (jxz : inout time; xwfvdfa : buffer severity_level; ugtrbsoin : inout std_logic_vector(1 to 4); vxmbjwld : inout integer);
end b;

library ieee;
use ieee.std_logic_1164.all;

architecture pdfbf of b is
  signal tzzks : std_logic_vector(3 to 1);
begin
  fyfqrmwaat : entity work.vakmpa
    port map (tcmz => tzzks);
  
  -- Single-driven assignments
  vxmbjwld <= vxmbjwld;
  jxz <= jxz;
  
  -- Multi-driven assignments
  ugtrbsoin <= ('H', '0', 'W', 'U');
end pdfbf;

library ieee;
use ieee.std_logic_1164.all;

entity mqudnpwr is
  port (szkvhyxqo : linkage boolean; np : in std_logic);
end mqudnpwr;

library ieee;
use ieee.std_logic_1164.all;

architecture d of mqudnpwr is
  signal iouvzyj : integer;
  signal ha : std_logic_vector(1 to 4);
  signal ymaph : severity_level;
  signal xpddbvged : time;
  signal oe : std_logic_vector(3 to 1);
begin
  qkrfjdt : entity work.vakmpa
    port map (tcmz => oe);
  zptewhqtm : entity work.b
    port map (jxz => xpddbvged, xwfvdfa => ymaph, ugtrbsoin => ha, vxmbjwld => iouvzyj);
  
  -- Multi-driven assignments
  ha <= "0L0W";
  oe <= oe;
end d;

library ieee;
use ieee.std_logic_1164.all;

entity a is
  port (dhnerr : out time; lwy : linkage time; nju : out std_logic_vector(0 to 4));
end a;

library ieee;
use ieee.std_logic_1164.all;

architecture zhfpadhl of a is
  signal ochnipndn : std_logic;
  signal rfahgsfblz : boolean;
  signal jct : integer;
  signal kxjc : std_logic_vector(1 to 4);
  signal vv : severity_level;
  signal wasxuoom : std_logic_vector(3 to 1);
begin
  ftansxsiub : entity work.vakmpa
    port map (tcmz => wasxuoom);
  ku : entity work.vakmpa
    port map (tcmz => wasxuoom);
  ljm : entity work.b
    port map (jxz => dhnerr, xwfvdfa => vv, ugtrbsoin => kxjc, vxmbjwld => jct);
  qzuamqxj : entity work.mqudnpwr
    port map (szkvhyxqo => rfahgsfblz, np => ochnipndn);
  
  -- Multi-driven assignments
  ochnipndn <= ochnipndn;
  nju <= "LLXZH";
  kxjc <= "W1X1";
  nju <= nju;
end zhfpadhl;



-- Seed after: 3450740698051590243,4483133019030050441
