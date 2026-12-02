-- Seed: 2336250380899785940,2259663154338362583

library ieee;
use ieee.std_logic_1164.all;

entity hoqx is
  port (drdabob : buffer integer; llydt : inout std_logic_vector(0 downto 3); m : out time; eiiytky : in boolean);
end hoqx;

architecture pishwztgs of hoqx is
  
begin
  -- Multi-driven assignments
  llydt <= "";
  llydt <= llydt;
end pishwztgs;

entity nhgt is
  port (uxw : out time; nhuqu : in bit);
end nhgt;

library ieee;
use ieee.std_logic_1164.all;

architecture j of nhgt is
  signal iwerhizjxq : time;
  signal bwjeuhkvi : std_logic_vector(0 downto 3);
  signal sjvdrgqnm : integer;
  signal ndb : std_logic_vector(0 downto 3);
  signal ytkd : integer;
  signal ychvizoe : boolean;
  signal o : time;
  signal pedr : integer;
  signal slegpbt : boolean;
  signal fduuxn : time;
  signal vxvlz : std_logic_vector(0 downto 3);
  signal cq : integer;
begin
  giirh : entity work.hoqx
    port map (drdabob => cq, llydt => vxvlz, m => fduuxn, eiiytky => slegpbt);
  zqueweze : entity work.hoqx
    port map (drdabob => pedr, llydt => vxvlz, m => o, eiiytky => ychvizoe);
  ic : entity work.hoqx
    port map (drdabob => ytkd, llydt => ndb, m => uxw, eiiytky => slegpbt);
  ecpxpov : entity work.hoqx
    port map (drdabob => sjvdrgqnm, llydt => bwjeuhkvi, m => iwerhizjxq, eiiytky => slegpbt);
  
  -- Multi-driven assignments
  vxvlz <= (others => '0');
end j;

entity ghrff is
  port (cdvnwlsgd : in boolean_vector(0 to 3); usyzngte : linkage time);
end ghrff;

library ieee;
use ieee.std_logic_1164.all;

architecture dxywfl of ghrff is
  signal rq : time;
  signal yktlozfm : integer;
  signal xzgjd : bit;
  signal cvd : time;
  signal uis : boolean;
  signal wwrgn : time;
  signal pj : integer;
  signal p : boolean;
  signal bqpabtzrff : time;
  signal jozszct : std_logic_vector(0 downto 3);
  signal oxvbfwd : integer;
begin
  cjr : entity work.hoqx
    port map (drdabob => oxvbfwd, llydt => jozszct, m => bqpabtzrff, eiiytky => p);
  r : entity work.hoqx
    port map (drdabob => pj, llydt => jozszct, m => wwrgn, eiiytky => uis);
  nh : entity work.nhgt
    port map (uxw => cvd, nhuqu => xzgjd);
  qayayzyf : entity work.hoqx
    port map (drdabob => yktlozfm, llydt => jozszct, m => rq, eiiytky => p);
  
  -- Single-driven assignments
  uis <= uis;
  p <= TRUE;
  xzgjd <= xzgjd;
  
  -- Multi-driven assignments
  jozszct <= jozszct;
end dxywfl;



-- Seed after: 3732983779151503681,2259663154338362583
