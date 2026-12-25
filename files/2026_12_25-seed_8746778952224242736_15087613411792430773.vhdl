-- Seed: 8746778952224242736,15087613411792430773

library ieee;
use ieee.std_logic_1164.all;

entity tyrdqutwx is
  port (r : buffer integer; dxpcl : inout std_logic);
end tyrdqutwx;

architecture h of tyrdqutwx is
  
begin
  
end h;

entity xay is
  port (fjp : buffer integer; rrvahl : buffer integer_vector(3 to 0));
end xay;

library ieee;
use ieee.std_logic_1164.all;

architecture ip of xay is
  signal qo : std_logic;
  signal rqmgnyhc : integer;
  signal eweikgpnu : std_logic;
  signal rmgbjx : integer;
  signal goos : std_logic;
  signal j : integer;
  signal ewpmtq : std_logic;
  signal bwbnxwyyd : integer;
begin
  lyqgdq : entity work.tyrdqutwx
    port map (r => bwbnxwyyd, dxpcl => ewpmtq);
  zddluuxk : entity work.tyrdqutwx
    port map (r => j, dxpcl => goos);
  pmtbxl : entity work.tyrdqutwx
    port map (r => rmgbjx, dxpcl => eweikgpnu);
  ohwv : entity work.tyrdqutwx
    port map (r => rqmgnyhc, dxpcl => qo);
  
  -- Single-driven assignments
  rrvahl <= (others => 0);
  fjp <= 43322;
  
  -- Multi-driven assignments
  goos <= 'U';
  ewpmtq <= 'Z';
  qo <= goos;
end ip;



-- Seed after: 12657168234922096893,15087613411792430773
