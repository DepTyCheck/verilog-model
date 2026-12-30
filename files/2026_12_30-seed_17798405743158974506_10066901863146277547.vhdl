-- Seed: 17798405743158974506,10066901863146277547

library ieee;
use ieee.std_logic_1164.all;

entity mhwxj is
  port (aqm : buffer std_logic_vector(2 downto 0));
end mhwxj;

architecture fccivu of mhwxj is
  
begin
  
end fccivu;

library ieee;
use ieee.std_logic_1164.all;

entity gx is
  port (klfhfdhbk : inout std_logic_vector(1 downto 0); xsjffo : out integer; kx : in severity_level; uuptkpx : inout time_vector(3 downto 1));
end gx;

library ieee;
use ieee.std_logic_1164.all;

architecture i of gx is
  signal s : std_logic_vector(2 downto 0);
begin
  zzubqf : entity work.mhwxj
    port map (aqm => s);
  
  -- Single-driven assignments
  uuptkpx <= uuptkpx;
  xsjffo <= 2#11#;
  
  -- Multi-driven assignments
  klfhfdhbk <= ('W', 'H');
  s <= ('X', 'Z', 'U');
  s <= "011";
end i;

library ieee;
use ieee.std_logic_1164.all;

entity ejbsefdscn is
  port (ci : inout real; yqwijaiai : buffer boolean; jutmzbv : out std_logic_vector(4 downto 2));
end ejbsefdscn;

library ieee;
use ieee.std_logic_1164.all;

architecture fcsttcg of ejbsefdscn is
  signal hbsivkub : time_vector(3 downto 1);
  signal cinlfy : integer;
  signal skidjvcd : std_logic_vector(1 downto 0);
  signal ohxfclfgiv : time_vector(3 downto 1);
  signal hufc : severity_level;
  signal onzhpklf : integer;
  signal gvvdfkfmip : std_logic_vector(1 downto 0);
  signal bxqojma : std_logic_vector(2 downto 0);
begin
  wseuo : entity work.mhwxj
    port map (aqm => bxqojma);
  lpkjoq : entity work.gx
    port map (klfhfdhbk => gvvdfkfmip, xsjffo => onzhpklf, kx => hufc, uuptkpx => ohxfclfgiv);
  jumwchdh : entity work.gx
    port map (klfhfdhbk => skidjvcd, xsjffo => cinlfy, kx => hufc, uuptkpx => hbsivkub);
  xpulxb : entity work.mhwxj
    port map (aqm => jutmzbv);
end fcsttcg;



-- Seed after: 7144330246404797732,10066901863146277547
