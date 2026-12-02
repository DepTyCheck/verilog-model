-- Seed: 8685953689673333683,2259663154338362583

library ieee;
use ieee.std_logic_1164.all;

entity cvafx is
  port (bbzpnipew : out std_logic_vector(0 downto 0); xgneyxuu : linkage time; idd : in time);
end cvafx;

architecture dmgpct of cvafx is
  
begin
  
end dmgpct;

library ieee;
use ieee.std_logic_1164.all;

entity kfgsytuj is
  port (gzrf : linkage real_vector(1 downto 0); mthcxixas : out std_logic; bbipr : buffer time; znnhc : linkage std_logic_vector(4 downto 4));
end kfgsytuj;

library ieee;
use ieee.std_logic_1164.all;

architecture vwzzc of kfgsytuj is
  signal cg : time;
  signal mvj : time;
  signal tboyeefvli : time;
  signal e : time;
  signal bfoxdemi : std_logic_vector(0 downto 0);
begin
  povgt : entity work.cvafx
    port map (bbzpnipew => bfoxdemi, xgneyxuu => bbipr, idd => bbipr);
  farudvd : entity work.cvafx
    port map (bbzpnipew => bfoxdemi, xgneyxuu => e, idd => tboyeefvli);
  an : entity work.cvafx
    port map (bbzpnipew => bfoxdemi, xgneyxuu => tboyeefvli, idd => mvj);
  ygn : entity work.cvafx
    port map (bbzpnipew => bfoxdemi, xgneyxuu => mvj, idd => cg);
  
  -- Single-driven assignments
  cg <= 4_3 fs;
end vwzzc;



-- Seed after: 16210022788398504722,2259663154338362583
