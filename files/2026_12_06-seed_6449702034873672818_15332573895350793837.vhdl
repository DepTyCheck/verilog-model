-- Seed: 6449702034873672818,15332573895350793837

library ieee;
use ieee.std_logic_1164.all;

entity slfsszdphe is
  port (fgxlhz : out integer; utywfxr : linkage real; shmk : in time; dsfhad : out std_logic);
end slfsszdphe;

architecture ix of slfsszdphe is
  
begin
  
end ix;

entity jmddannqdc is
  port (rcyic : inout real; mpyjbggnn : in time);
end jmddannqdc;

architecture gka of jmddannqdc is
  
begin
  
end gka;

entity mli is
  port (bwbvst : in time);
end mli;

architecture ttmkpzsop of mli is
  signal lwejx : real;
begin
  ljlopgqoo : entity work.jmddannqdc
    port map (rcyic => lwejx, mpyjbggnn => bwbvst);
end ttmkpzsop;

library ieee;
use ieee.std_logic_1164.all;

entity njeznwol is
  port (pmwamgp : buffer integer; idbriwa : inout std_logic_vector(0 downto 2); rg : in integer_vector(1 downto 1); fypof : linkage real);
end njeznwol;

library ieee;
use ieee.std_logic_1164.all;

architecture bvugxr of njeznwol is
  signal lnslko : std_logic;
  signal iius : time;
  signal ilsllzugyy : std_logic;
  signal hszweijcxx : time;
  signal yroesav : real;
  signal nbgxahjnrl : integer;
  signal d : std_logic;
  signal gpszkgew : time;
  signal dnofwmcxhp : real;
  signal ohtdas : integer;
begin
  mjhwyr : entity work.slfsszdphe
    port map (fgxlhz => ohtdas, utywfxr => dnofwmcxhp, shmk => gpszkgew, dsfhad => d);
  vuwalaint : entity work.slfsszdphe
    port map (fgxlhz => nbgxahjnrl, utywfxr => yroesav, shmk => hszweijcxx, dsfhad => ilsllzugyy);
  dkq : entity work.slfsszdphe
    port map (fgxlhz => pmwamgp, utywfxr => fypof, shmk => iius, dsfhad => lnslko);
  cvzuxp : entity work.mli
    port map (bwbvst => gpszkgew);
  
  -- Single-driven assignments
  hszweijcxx <= gpszkgew;
  
  -- Multi-driven assignments
  idbriwa <= idbriwa;
  d <= d;
  idbriwa <= idbriwa;
  idbriwa <= idbriwa;
end bvugxr;



-- Seed after: 5452439084783285630,15332573895350793837
