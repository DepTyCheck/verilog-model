-- Seed: 12371910820965056788,17697310114287463407

library ieee;
use ieee.std_logic_1164.all;

entity pmnrws is
  port (wu : linkage std_logic; pkzaceu : in std_logic_vector(1 to 0); lwcq : buffer integer);
end pmnrws;

architecture suvghlah of pmnrws is
  
begin
  -- Single-driven assignments
  lwcq <= lwcq;
end suvghlah;

library ieee;
use ieee.std_logic_1164.all;

entity hsm is
  port (gbhkaxoo : inout real; qd : out integer; d : out std_logic_vector(4 to 3); oqdm : buffer bit);
end hsm;

library ieee;
use ieee.std_logic_1164.all;

architecture jhhrixioz of hsm is
  signal iptqign : integer;
  signal xbdictuto : std_logic;
  signal rm : std_logic_vector(1 to 0);
  signal muk : integer;
  signal nmsz : std_logic_vector(1 to 0);
  signal fdoagc : std_logic;
begin
  j : entity work.pmnrws
    port map (wu => fdoagc, pkzaceu => nmsz, lwcq => muk);
  gvyi : entity work.pmnrws
    port map (wu => fdoagc, pkzaceu => rm, lwcq => qd);
  qsea : entity work.pmnrws
    port map (wu => xbdictuto, pkzaceu => d, lwcq => iptqign);
  
  -- Multi-driven assignments
  d <= (others => '0');
end jhhrixioz;

entity daxhshcta is
  port (laernmil : in time_vector(3 to 0));
end daxhshcta;

library ieee;
use ieee.std_logic_1164.all;

architecture fmugbqmyc of daxhshcta is
  signal weyhp : integer;
  signal ubknzfgwdp : std_logic_vector(1 to 0);
  signal suvb : std_logic;
  signal qimlru : integer;
  signal ezphqlcv : std_logic;
  signal yjcaer : integer;
  signal mrsqx : std_logic_vector(1 to 0);
  signal yxi : integer;
  signal evkclyghe : std_logic_vector(1 to 0);
  signal zc : std_logic;
begin
  rrhlqlhke : entity work.pmnrws
    port map (wu => zc, pkzaceu => evkclyghe, lwcq => yxi);
  uqjscu : entity work.pmnrws
    port map (wu => zc, pkzaceu => mrsqx, lwcq => yjcaer);
  qcm : entity work.pmnrws
    port map (wu => ezphqlcv, pkzaceu => evkclyghe, lwcq => qimlru);
  mh : entity work.pmnrws
    port map (wu => suvb, pkzaceu => ubknzfgwdp, lwcq => weyhp);
  
  -- Multi-driven assignments
  suvb <= zc;
  ubknzfgwdp <= (others => '0');
end fmugbqmyc;

library ieee;
use ieee.std_logic_1164.all;

entity dajedef is
  port (jirdlfod : out time; oz : inout std_logic);
end dajedef;

library ieee;
use ieee.std_logic_1164.all;

architecture gncvlsca of dajedef is
  signal wzpuunbz : integer;
  signal dx : std_logic_vector(1 to 0);
  signal vadwel : time_vector(3 to 0);
  signal rxymk : integer;
  signal kzwgytztz : bit;
  signal ivoujdtnyw : std_logic_vector(1 to 0);
  signal xrdwyzt : integer;
  signal qlgesvcu : real;
begin
  xkjyrkxjmu : entity work.hsm
    port map (gbhkaxoo => qlgesvcu, qd => xrdwyzt, d => ivoujdtnyw, oqdm => kzwgytztz);
  lhvuyjm : entity work.pmnrws
    port map (wu => oz, pkzaceu => ivoujdtnyw, lwcq => rxymk);
  dbblnd : entity work.daxhshcta
    port map (laernmil => vadwel);
  vzccohuj : entity work.pmnrws
    port map (wu => oz, pkzaceu => dx, lwcq => wzpuunbz);
  
  -- Single-driven assignments
  jirdlfod <= jirdlfod;
  vadwel <= vadwel;
  
  -- Multi-driven assignments
  dx <= "";
  oz <= oz;
end gncvlsca;



-- Seed after: 17633142235326244958,17697310114287463407
