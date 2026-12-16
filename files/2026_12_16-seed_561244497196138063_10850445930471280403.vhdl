-- Seed: 561244497196138063,10850445930471280403

library ieee;
use ieee.std_logic_1164.all;

entity vtgdsbltu is
  port (nna : linkage time; zdcekmye : inout std_logic; e : buffer severity_level; humsutxqji : buffer real);
end vtgdsbltu;

architecture bzipyxsaxz of vtgdsbltu is
  
begin
  -- Single-driven assignments
  humsutxqji <= 2#001.1_0_0_1#;
  e <= NOTE;
end bzipyxsaxz;

library ieee;
use ieee.std_logic_1164.all;

entity txmbzw is
  port (rxsg : buffer std_logic);
end txmbzw;

architecture zpqblqs of txmbzw is
  signal wpikm : real;
  signal phiyrc : severity_level;
  signal l : time;
begin
  bacfsoy : entity work.vtgdsbltu
    port map (nna => l, zdcekmye => rxsg, e => phiyrc, humsutxqji => wpikm);
  
  -- Multi-driven assignments
  rxsg <= 'H';
  rxsg <= 'U';
end zpqblqs;

library ieee;
use ieee.std_logic_1164.all;

entity vk is
  port (ejvbm : buffer std_logic; n : linkage time_vector(2 to 3); hpxnyblecl : inout integer; hf : buffer severity_level);
end vk;

library ieee;
use ieee.std_logic_1164.all;

architecture bnncnt of vk is
  signal ut : real;
  signal puceruvuk : std_logic;
  signal vca : time;
  signal c : real;
  signal deef : severity_level;
  signal voxcwv : time;
  signal jqxlxug : real;
  signal zm : severity_level;
  signal yd : std_logic;
  signal ykryibyc : time;
begin
  cmqyfgjhg : entity work.vtgdsbltu
    port map (nna => ykryibyc, zdcekmye => yd, e => zm, humsutxqji => jqxlxug);
  el : entity work.vtgdsbltu
    port map (nna => voxcwv, zdcekmye => ejvbm, e => deef, humsutxqji => c);
  crhhcmeqj : entity work.txmbzw
    port map (rxsg => ejvbm);
  akgqra : entity work.vtgdsbltu
    port map (nna => vca, zdcekmye => puceruvuk, e => hf, humsutxqji => ut);
  
  -- Multi-driven assignments
  ejvbm <= ejvbm;
  ejvbm <= ejvbm;
  puceruvuk <= ejvbm;
end bnncnt;



-- Seed after: 1998130193055182774,10850445930471280403
