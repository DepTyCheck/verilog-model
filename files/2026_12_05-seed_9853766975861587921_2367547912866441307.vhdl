-- Seed: 9853766975861587921,2367547912866441307

library ieee;
use ieee.std_logic_1164.all;

entity iplu is
  port (vzzbtm : inout std_logic; r : out integer);
end iplu;

architecture m of iplu is
  
begin
  -- Single-driven assignments
  r <= r;
  
  -- Multi-driven assignments
  vzzbtm <= vzzbtm;
  vzzbtm <= 'U';
  vzzbtm <= vzzbtm;
  vzzbtm <= 'L';
end m;

library ieee;
use ieee.std_logic_1164.all;

entity gejycidny is
  port (hz : out std_logic_vector(2 to 2); njfgq : buffer integer);
end gejycidny;

library ieee;
use ieee.std_logic_1164.all;

architecture fmqgfswp of gejycidny is
  signal emovjou : integer;
  signal srblf : integer;
  signal ajrp : std_logic;
begin
  sxqqv : entity work.iplu
    port map (vzzbtm => ajrp, r => srblf);
  hcdse : entity work.iplu
    port map (vzzbtm => ajrp, r => njfgq);
  xavswkvse : entity work.iplu
    port map (vzzbtm => ajrp, r => emovjou);
  
  -- Multi-driven assignments
  hz <= (others => 'X');
end fmqgfswp;

library ieee;
use ieee.std_logic_1164.all;

entity ggtinh is
  port (y : inout std_logic_vector(3 downto 4); wljs : linkage time; vqcgbrukxe : buffer time; rubsztigo : inout time);
end ggtinh;

library ieee;
use ieee.std_logic_1164.all;

architecture lfv of ggtinh is
  signal qgrt : integer;
  signal vprdbna : std_logic;
  signal womgqwx : integer;
  signal txaok : std_logic;
  signal iybgimhjwd : integer;
  signal jmopcbq : std_logic;
  signal iiz : integer;
  signal jtumqot : std_logic;
begin
  jrhkagw : entity work.iplu
    port map (vzzbtm => jtumqot, r => iiz);
  iely : entity work.iplu
    port map (vzzbtm => jmopcbq, r => iybgimhjwd);
  ufconkjo : entity work.iplu
    port map (vzzbtm => txaok, r => womgqwx);
  mpq : entity work.iplu
    port map (vzzbtm => vprdbna, r => qgrt);
  
  -- Single-driven assignments
  rubsztigo <= rubsztigo;
  
  -- Multi-driven assignments
  y <= (others => '0');
  y <= "";
  y <= "";
  jtumqot <= 'X';
end lfv;



-- Seed after: 8819167253269386794,2367547912866441307
