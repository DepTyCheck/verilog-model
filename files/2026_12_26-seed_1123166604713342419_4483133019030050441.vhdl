-- Seed: 1123166604713342419,4483133019030050441

library ieee;
use ieee.std_logic_1164.all;

entity klkgzpiabo is
  port (k : out integer; vzcczmzt : linkage severity_level; zsf : linkage std_logic);
end klkgzpiabo;

architecture aqrsesgz of klkgzpiabo is
  
begin
  -- Single-driven assignments
  k <= 16#F#;
end aqrsesgz;

library ieee;
use ieee.std_logic_1164.all;

entity ejyu is
  port (wdwmqus : in std_logic_vector(3 to 0));
end ejyu;

library ieee;
use ieee.std_logic_1164.all;

architecture eqdysqzomw of ejyu is
  signal qdqikrid : severity_level;
  signal v : integer;
  signal tcrdiqn : std_logic;
  signal gdnnyp : severity_level;
  signal hgoswgzvx : integer;
  signal erhzlmlfof : severity_level;
  signal vqrm : integer;
  signal pxu : std_logic;
  signal pb : severity_level;
  signal jxp : integer;
begin
  vtwi : entity work.klkgzpiabo
    port map (k => jxp, vzcczmzt => pb, zsf => pxu);
  dtuhakxv : entity work.klkgzpiabo
    port map (k => vqrm, vzcczmzt => erhzlmlfof, zsf => pxu);
  fa : entity work.klkgzpiabo
    port map (k => hgoswgzvx, vzcczmzt => gdnnyp, zsf => tcrdiqn);
  hkpavrhmq : entity work.klkgzpiabo
    port map (k => v, vzcczmzt => qdqikrid, zsf => pxu);
  
  -- Multi-driven assignments
  tcrdiqn <= pxu;
  pxu <= pxu;
end eqdysqzomw;

entity dq is
  port (llbefdk : in boolean_vector(0 to 4); am : inout string(3 downto 2); gaczj : out severity_level);
end dq;

library ieee;
use ieee.std_logic_1164.all;

architecture az of dq is
  signal w : integer;
  signal ebyiz : std_logic;
  signal zxcwcuchj : severity_level;
  signal ojgm : integer;
begin
  kz : entity work.klkgzpiabo
    port map (k => ojgm, vzcczmzt => zxcwcuchj, zsf => ebyiz);
  xpfnenlp : entity work.klkgzpiabo
    port map (k => w, vzcczmzt => gaczj, zsf => ebyiz);
end az;

entity udgynmfs is
  port (c : buffer integer; giklnk : in integer; su : linkage integer);
end udgynmfs;

library ieee;
use ieee.std_logic_1164.all;

architecture bdzvwn of udgynmfs is
  signal a : std_logic;
  signal hgklawgsa : severity_level;
  signal pvpwdgaep : integer;
  signal rvtzqv : std_logic_vector(3 to 0);
  signal aalgkgdqy : severity_level;
  signal dj : string(3 downto 2);
  signal vwusufwipx : boolean_vector(0 to 4);
begin
  amk : entity work.dq
    port map (llbefdk => vwusufwipx, am => dj, gaczj => aalgkgdqy);
  novgotjolo : entity work.ejyu
    port map (wdwmqus => rvtzqv);
  mo : entity work.klkgzpiabo
    port map (k => pvpwdgaep, vzcczmzt => hgklawgsa, zsf => a);
  
  -- Single-driven assignments
  vwusufwipx <= vwusufwipx;
  
  -- Multi-driven assignments
  a <= 'L';
  rvtzqv <= rvtzqv;
  a <= a;
  rvtzqv <= "";
end bdzvwn;



-- Seed after: 10255078975351633220,4483133019030050441
