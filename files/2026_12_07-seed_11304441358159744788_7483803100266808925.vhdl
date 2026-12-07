-- Seed: 11304441358159744788,7483803100266808925

library ieee;
use ieee.std_logic_1164.all;

entity gm is
  port (zcmlusnof : out integer; nkmxezx : out std_logic; zzguuevl : buffer std_logic; pmjiahrkn : out time);
end gm;

architecture ype of gm is
  
begin
  -- Single-driven assignments
  pmjiahrkn <= 1 min;
  zcmlusnof <= 3_1;
end ype;

library ieee;
use ieee.std_logic_1164.all;

entity tcqulmqb is
  port (wvswk : in std_logic; oidrj : linkage real);
end tcqulmqb;

library ieee;
use ieee.std_logic_1164.all;

architecture yreb of tcqulmqb is
  signal pbxxzdzi : time;
  signal qojcsylh : std_logic;
  signal xud : integer;
  signal kl : time;
  signal aaygfkir : std_logic;
  signal mfgxtpabt : integer;
  signal gpfl : time;
  signal vtet : std_logic;
  signal co : std_logic;
  signal fesf : integer;
  signal wclbzgbj : time;
  signal oly : std_logic;
  signal ve : integer;
begin
  rtssphl : entity work.gm
    port map (zcmlusnof => ve, nkmxezx => oly, zzguuevl => oly, pmjiahrkn => wclbzgbj);
  npzsnwzj : entity work.gm
    port map (zcmlusnof => fesf, nkmxezx => co, zzguuevl => vtet, pmjiahrkn => gpfl);
  fecaknwvph : entity work.gm
    port map (zcmlusnof => mfgxtpabt, nkmxezx => oly, zzguuevl => aaygfkir, pmjiahrkn => kl);
  rrbochrqk : entity work.gm
    port map (zcmlusnof => xud, nkmxezx => aaygfkir, zzguuevl => qojcsylh, pmjiahrkn => pbxxzdzi);
  
  -- Multi-driven assignments
  oly <= wvswk;
  co <= 'L';
  oly <= wvswk;
end yreb;



-- Seed after: 485595535490217271,7483803100266808925
