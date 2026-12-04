-- Seed: 7718048071214488061,9127757137519758991

library ieee;
use ieee.std_logic_1164.all;

entity spz is
  port (co : buffer std_logic);
end spz;

architecture gbfhvbgsbb of spz is
  
begin
  -- Multi-driven assignments
  co <= co;
end gbfhvbgsbb;

library ieee;
use ieee.std_logic_1164.all;

entity qmilsxzfsz is
  port (ukxoit : inout real; guuwvdyk : in real; hsngsr : out std_logic);
end qmilsxzfsz;

library ieee;
use ieee.std_logic_1164.all;

architecture bilydnohp of qmilsxzfsz is
  signal oaa : std_logic;
  signal qb : std_logic;
  signal plck : std_logic;
begin
  tlgqhv : entity work.spz
    port map (co => plck);
  om : entity work.spz
    port map (co => qb);
  btyetsbdyp : entity work.spz
    port map (co => oaa);
  vcg : entity work.spz
    port map (co => plck);
  
  -- Single-driven assignments
  ukxoit <= guuwvdyk;
end bilydnohp;

entity vwiewqtll is
  port (dldcdjqvhv : out real; wltplbfphm : out time; esut : linkage time);
end vwiewqtll;

library ieee;
use ieee.std_logic_1164.all;

architecture agbbikeehn of vwiewqtll is
  signal wjx : std_logic;
  signal lnfod : std_logic;
  signal r : std_logic;
begin
  xi : entity work.spz
    port map (co => r);
  cvucxehpnj : entity work.spz
    port map (co => lnfod);
  f : entity work.spz
    port map (co => wjx);
  vmdrworbr : entity work.spz
    port map (co => wjx);
  
  -- Single-driven assignments
  wltplbfphm <= 2#100# us;
  dldcdjqvhv <= 16#DA34.4E1#;
end agbbikeehn;

library ieee;
use ieee.std_logic_1164.all;

entity knj is
  port (dqztdx : linkage bit; aycvfdotd : in real_vector(2 to 1); hforew : out std_logic);
end knj;

architecture erywp of knj is
  signal djpiq : time;
  signal milc : time;
  signal snkttja : time;
  signal fxls : time;
  signal ckjmwwtg : real;
  signal wdakgibo : real;
  signal hnuu : real;
begin
  ecvcm : entity work.qmilsxzfsz
    port map (ukxoit => hnuu, guuwvdyk => wdakgibo, hsngsr => hforew);
  ersrxqk : entity work.vwiewqtll
    port map (dldcdjqvhv => ckjmwwtg, wltplbfphm => fxls, esut => snkttja);
  czcmftnu : entity work.vwiewqtll
    port map (dldcdjqvhv => wdakgibo, wltplbfphm => milc, esut => djpiq);
  
  -- Multi-driven assignments
  hforew <= '-';
  hforew <= hforew;
  hforew <= '-';
end erywp;



-- Seed after: 6634279970894426535,9127757137519758991
