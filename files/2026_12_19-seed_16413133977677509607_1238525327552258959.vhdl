-- Seed: 16413133977677509607,1238525327552258959

library ieee;
use ieee.std_logic_1164.all;

entity gpqh is
  port (gprfjx : inout std_logic; tyhfagcsa : in std_logic; dkoklpaop : buffer integer; uaaucz : linkage string(2 downto 4));
end gpqh;

architecture tmyiucaxy of gpqh is
  
begin
  -- Single-driven assignments
  dkoklpaop <= 2#0111#;
  
  -- Multi-driven assignments
  gprfjx <= gprfjx;
  gprfjx <= 'W';
end tmyiucaxy;

library ieee;
use ieee.std_logic_1164.all;

entity acuexwzo is
  port (aghhfewh : in std_logic; fs : in std_logic);
end acuexwzo;

library ieee;
use ieee.std_logic_1164.all;

architecture drohxenyrn of acuexwzo is
  signal hifzj : string(2 downto 4);
  signal joueiz : integer;
  signal k : std_logic;
  signal wqf : string(2 downto 4);
  signal xkflplhahc : integer;
  signal ry : std_logic;
  signal mzmorvqem : string(2 downto 4);
  signal ptocluyt : integer;
  signal dznmjnsz : string(2 downto 4);
  signal jvqed : integer;
  signal yuh : std_logic;
  signal txylosccee : std_logic;
begin
  y : entity work.gpqh
    port map (gprfjx => txylosccee, tyhfagcsa => yuh, dkoklpaop => jvqed, uaaucz => dznmjnsz);
  veefjk : entity work.gpqh
    port map (gprfjx => yuh, tyhfagcsa => yuh, dkoklpaop => ptocluyt, uaaucz => mzmorvqem);
  kh : entity work.gpqh
    port map (gprfjx => yuh, tyhfagcsa => ry, dkoklpaop => xkflplhahc, uaaucz => wqf);
  dhslwg : entity work.gpqh
    port map (gprfjx => yuh, tyhfagcsa => k, dkoklpaop => joueiz, uaaucz => hifzj);
end drohxenyrn;

entity arcqhrrdnu is
  port (mnicsdjkmc : inout time; jua : inout time);
end arcqhrrdnu;

library ieee;
use ieee.std_logic_1164.all;

architecture yub of arcqhrrdnu is
  signal ze : string(2 downto 4);
  signal yfqvslmehr : integer;
  signal lhepophrw : std_logic;
  signal fiedoll : string(2 downto 4);
  signal twixa : integer;
  signal tvaiwmlg : string(2 downto 4);
  signal pqfqt : integer;
  signal hvhki : std_logic;
  signal ozskika : std_logic;
begin
  gnceupbob : entity work.acuexwzo
    port map (aghhfewh => ozskika, fs => ozskika);
  isukngodb : entity work.gpqh
    port map (gprfjx => ozskika, tyhfagcsa => hvhki, dkoklpaop => pqfqt, uaaucz => tvaiwmlg);
  zoec : entity work.gpqh
    port map (gprfjx => ozskika, tyhfagcsa => ozskika, dkoklpaop => twixa, uaaucz => fiedoll);
  odqx : entity work.gpqh
    port map (gprfjx => ozskika, tyhfagcsa => lhepophrw, dkoklpaop => yfqvslmehr, uaaucz => ze);
  
  -- Single-driven assignments
  mnicsdjkmc <= 2.20 us;
  jua <= jua;
  
  -- Multi-driven assignments
  hvhki <= 'U';
  ozskika <= 'Z';
  hvhki <= 'X';
end yub;



-- Seed after: 10568871294999436912,1238525327552258959
