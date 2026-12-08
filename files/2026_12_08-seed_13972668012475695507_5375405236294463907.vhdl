-- Seed: 13972668012475695507,5375405236294463907

library ieee;
use ieee.std_logic_1164.all;

entity gesh is
  port (zfrlams : in real; hzdwm : out std_logic_vector(2 to 2); k : inout real);
end gesh;

architecture fjer of gesh is
  
begin
  -- Multi-driven assignments
  hzdwm <= hzdwm;
end fjer;

library ieee;
use ieee.std_logic_1164.all;

entity xa is
  port (pyuxf : buffer std_logic_vector(4 to 4); xqyualfri : buffer real; gcj : buffer std_logic; ijyml : inout std_logic_vector(0 downto 1));
end xa;

library ieee;
use ieee.std_logic_1164.all;

architecture rvjtxwesx of xa is
  signal gzqfcxart : std_logic_vector(2 to 2);
  signal unpuri : real;
  signal li : std_logic_vector(2 to 2);
  signal xeybilqw : real;
  signal m : std_logic_vector(2 to 2);
begin
  qdg : entity work.gesh
    port map (zfrlams => xqyualfri, hzdwm => m, k => xeybilqw);
  lg : entity work.gesh
    port map (zfrlams => xeybilqw, hzdwm => li, k => xqyualfri);
  jh : entity work.gesh
    port map (zfrlams => unpuri, hzdwm => gzqfcxart, k => unpuri);
  
  -- Multi-driven assignments
  pyuxf <= "0";
  gzqfcxart <= "H";
  ijyml <= (others => '0');
end rvjtxwesx;

entity z is
  port (iyfghpbiqf : buffer time; ojtmrg : out real; oucjx : in bit);
end z;

architecture slwlkhh of z is
  
begin
  -- Single-driven assignments
  ojtmrg <= ojtmrg;
  iyfghpbiqf <= 8#0_3_1# ms;
end slwlkhh;

library ieee;
use ieee.std_logic_1164.all;

entity xb is
  port (xtxkwku : inout bit; tagttix : inout std_logic_vector(1 to 2));
end xb;

library ieee;
use ieee.std_logic_1164.all;

architecture ay of xb is
  signal n : std_logic_vector(2 to 2);
  signal pyxbtkiq : real;
begin
  vbtfsim : entity work.gesh
    port map (zfrlams => pyxbtkiq, hzdwm => n, k => pyxbtkiq);
  
  -- Single-driven assignments
  xtxkwku <= xtxkwku;
  
  -- Multi-driven assignments
  tagttix <= tagttix;
  n <= n;
end ay;



-- Seed after: 11009374493492606734,5375405236294463907
