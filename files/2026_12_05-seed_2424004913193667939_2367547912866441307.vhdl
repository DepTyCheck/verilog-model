-- Seed: 2424004913193667939,2367547912866441307

library ieee;
use ieee.std_logic_1164.all;

entity fsrda is
  port (hj : in time; yc : out time; uaezpimfr : inout std_logic_vector(2 downto 3); yocaycjm : in time);
end fsrda;

architecture ustoami of fsrda is
  
begin
  -- Multi-driven assignments
  uaezpimfr <= (others => '0');
  uaezpimfr <= uaezpimfr;
end ustoami;

entity xukmt is
  port (dfzoytkaja : in integer);
end xukmt;

library ieee;
use ieee.std_logic_1164.all;

architecture pxlrcb of xukmt is
  signal d : std_logic_vector(2 downto 3);
  signal juxhaly : time;
begin
  wbus : entity work.fsrda
    port map (hj => juxhaly, yc => juxhaly, uaezpimfr => d, yocaycjm => juxhaly);
end pxlrcb;

entity gtlstn is
  port (ijh : in integer; w : inout bit; zjjiu : buffer integer; lggxdlxj : out time);
end gtlstn;

library ieee;
use ieee.std_logic_1164.all;

architecture fgfx of gtlstn is
  signal sxmmuotuf : time;
  signal xctnx : time;
  signal r : std_logic_vector(2 downto 3);
begin
  e : entity work.fsrda
    port map (hj => lggxdlxj, yc => lggxdlxj, uaezpimfr => r, yocaycjm => xctnx);
  ukdnzk : entity work.fsrda
    port map (hj => lggxdlxj, yc => xctnx, uaezpimfr => r, yocaycjm => sxmmuotuf);
  
  -- Single-driven assignments
  sxmmuotuf <= 2#11.0_1# ms;
  
  -- Multi-driven assignments
  r <= r;
  r <= r;
end fgfx;

library ieee;
use ieee.std_logic_1164.all;

entity teaawv is
  port (djszar : in real; bwr : linkage std_logic_vector(1 downto 2); bbuvc : buffer real; sizgxogp : out std_logic);
end teaawv;

library ieee;
use ieee.std_logic_1164.all;

architecture yyhcpt of teaawv is
  signal qldmtneevv : std_logic_vector(2 downto 3);
  signal wsimlgjqz : time;
begin
  zpiumbf : entity work.fsrda
    port map (hj => wsimlgjqz, yc => wsimlgjqz, uaezpimfr => qldmtneevv, yocaycjm => wsimlgjqz);
  
  -- Multi-driven assignments
  qldmtneevv <= "";
  sizgxogp <= sizgxogp;
end yyhcpt;



-- Seed after: 14132978854124749384,2367547912866441307
