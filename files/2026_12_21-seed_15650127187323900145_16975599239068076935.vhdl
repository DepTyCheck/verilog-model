-- Seed: 15650127187323900145,16975599239068076935

entity zyfftv is
  port (sblvmeikv : in time);
end zyfftv;

architecture kclq of zyfftv is
  
begin
  
end kclq;

library ieee;
use ieee.std_logic_1164.all;

entity xbkofgedqs is
  port (kgd : buffer std_logic; vph : out real; pzhyrk : out std_logic; qjdpzxtkgx : in std_logic);
end xbkofgedqs;

architecture ricvbmag of xbkofgedqs is
  signal pmltiwyggy : time;
begin
  sr : entity work.zyfftv
    port map (sblvmeikv => pmltiwyggy);
  mujepz : entity work.zyfftv
    port map (sblvmeikv => pmltiwyggy);
  
  -- Single-driven assignments
  vph <= 2#0_0.1_1_1#;
  pmltiwyggy <= pmltiwyggy;
  
  -- Multi-driven assignments
  pzhyrk <= 'U';
  pzhyrk <= qjdpzxtkgx;
  kgd <= 'H';
end ricvbmag;

entity iezjmkjx is
  port (fenehs : inout real_vector(1 to 3));
end iezjmkjx;

architecture co of iezjmkjx is
  
begin
  -- Single-driven assignments
  fenehs <= (1_1_4_2.0000, 1_4_0.0, 0_1_3.12);
end co;

library ieee;
use ieee.std_logic_1164.all;

entity kczv is
  port (urzfeph : inout std_logic; zsn : out std_logic; sdx : buffer std_logic_vector(4 to 1));
end kczv;

library ieee;
use ieee.std_logic_1164.all;

architecture b of kczv is
  signal hkfiwgur : time;
  signal vg : std_logic;
  signal lqquny : real;
begin
  tilukapr : entity work.xbkofgedqs
    port map (kgd => zsn, vph => lqquny, pzhyrk => vg, qjdpzxtkgx => vg);
  qusc : entity work.zyfftv
    port map (sblvmeikv => hkfiwgur);
  
  -- Single-driven assignments
  hkfiwgur <= 2#10101.11# ns;
  
  -- Multi-driven assignments
  zsn <= vg;
  sdx <= (others => '0');
  urzfeph <= zsn;
end b;



-- Seed after: 3475234360413177428,16975599239068076935
