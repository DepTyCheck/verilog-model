-- Seed: 16507162853701770875,14000770986744136287

entity gevh is
  port (iupt : in real_vector(2 to 2); inmb : out real);
end gevh;

architecture yqnrisct of gevh is
  
begin
  
end yqnrisct;

library ieee;
use ieee.std_logic_1164.all;

entity mnr is
  port (tyd : inout std_logic);
end mnr;

architecture uihgcwt of mnr is
  signal ucropp : real;
  signal qchfvcm : real_vector(2 to 2);
begin
  zltcrem : entity work.gevh
    port map (iupt => qchfvcm, inmb => ucropp);
  
  -- Single-driven assignments
  qchfvcm <= (others => 2#0010.1_0#);
  
  -- Multi-driven assignments
  tyd <= tyd;
  tyd <= tyd;
  tyd <= tyd;
end uihgcwt;

entity veplqxymm is
  port (zcvzufiou : inout bit_vector(0 to 0));
end veplqxymm;

library ieee;
use ieee.std_logic_1164.all;

architecture beh of veplqxymm is
  signal cpprbg : std_logic;
  signal pzqvuat : real;
  signal pjimkv : real_vector(2 to 2);
begin
  wswxbvgfk : entity work.gevh
    port map (iupt => pjimkv, inmb => pzqvuat);
  kpquxcnlcv : entity work.mnr
    port map (tyd => cpprbg);
  
  -- Multi-driven assignments
  cpprbg <= 'H';
end beh;

library ieee;
use ieee.std_logic_1164.all;

entity yihv is
  port (ud : inout character; hfpsp : buffer std_logic_vector(3 downto 4));
end yihv;

architecture ujmumqyqk of yihv is
  signal fzebcmzek : real;
  signal um : real_vector(2 to 2);
  signal xqsjvjqjwn : real;
  signal dnzao : real_vector(2 to 2);
  signal hrrtxdxo : bit_vector(0 to 0);
  signal zrmrkphcnc : bit_vector(0 to 0);
begin
  qgcae : entity work.veplqxymm
    port map (zcvzufiou => zrmrkphcnc);
  ocmzyepemw : entity work.veplqxymm
    port map (zcvzufiou => hrrtxdxo);
  iy : entity work.gevh
    port map (iupt => dnzao, inmb => xqsjvjqjwn);
  himgbo : entity work.gevh
    port map (iupt => um, inmb => fzebcmzek);
end ujmumqyqk;



-- Seed after: 12962663979926389873,14000770986744136287
