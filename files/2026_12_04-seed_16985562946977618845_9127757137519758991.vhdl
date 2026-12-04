-- Seed: 16985562946977618845,9127757137519758991

entity o is
  port (awrgzbmyy : out severity_level);
end o;

architecture taftkym of o is
  
begin
  -- Single-driven assignments
  awrgzbmyy <= awrgzbmyy;
end taftkym;

library ieee;
use ieee.std_logic_1164.all;

entity u is
  port (bjvmzwr : buffer std_logic_vector(3 downto 4); l : buffer time);
end u;

architecture axe of u is
  signal kgdzkrosy : severity_level;
  signal fuwgz : severity_level;
  signal jprvuihson : severity_level;
begin
  ncfgisdzd : entity work.o
    port map (awrgzbmyy => jprvuihson);
  mhbrzhqej : entity work.o
    port map (awrgzbmyy => fuwgz);
  ejyrfns : entity work.o
    port map (awrgzbmyy => kgdzkrosy);
  
  -- Single-driven assignments
  l <= 0 min;
end axe;

entity kpsvweqm is
  port (vsdtzqekr : inout severity_level);
end kpsvweqm;

library ieee;
use ieee.std_logic_1164.all;

architecture vxjjpugnxb of kpsvweqm is
  signal h : time;
  signal lmltnrd : std_logic_vector(3 downto 4);
begin
  incfuw : entity work.u
    port map (bjvmzwr => lmltnrd, l => h);
end vxjjpugnxb;

library ieee;
use ieee.std_logic_1164.all;

entity iuj is
  port (kpl : linkage std_logic_vector(2 downto 0); cv : inout time);
end iuj;

library ieee;
use ieee.std_logic_1164.all;

architecture bnsg of iuj is
  signal fjw : severity_level;
  signal jk : severity_level;
  signal kdolocupgk : std_logic_vector(3 downto 4);
  signal gzejkcyjzq : severity_level;
begin
  kgwacl : entity work.o
    port map (awrgzbmyy => gzejkcyjzq);
  gxxzmitivb : entity work.u
    port map (bjvmzwr => kdolocupgk, l => cv);
  zxwna : entity work.o
    port map (awrgzbmyy => jk);
  hse : entity work.kpsvweqm
    port map (vsdtzqekr => fjw);
  
  -- Multi-driven assignments
  kdolocupgk <= kdolocupgk;
  kdolocupgk <= "";
end bnsg;



-- Seed after: 2892663111093276235,9127757137519758991
