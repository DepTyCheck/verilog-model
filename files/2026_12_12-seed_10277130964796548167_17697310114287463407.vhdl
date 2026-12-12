-- Seed: 10277130964796548167,17697310114287463407

library ieee;
use ieee.std_logic_1164.all;

entity ydttdlylv is
  port (c : inout real; vxje : buffer real; uatxnfn : out std_logic_vector(2 to 3); rsbepjo : linkage std_logic_vector(3 downto 3));
end ydttdlylv;

architecture blkpzuqbw of ydttdlylv is
  
begin
  -- Single-driven assignments
  vxje <= 2#1001.111#;
  c <= vxje;
  
  -- Multi-driven assignments
  uatxnfn <= "H-";
  uatxnfn <= ('Z', 'L');
end blkpzuqbw;

entity bk is
  port (pqrummokg : in boolean; jsjeahnf : linkage boolean);
end bk;

library ieee;
use ieee.std_logic_1164.all;

architecture quo of bk is
  signal bnve : std_logic_vector(3 downto 3);
  signal nfiuoj : std_logic_vector(2 to 3);
  signal gfsewa : real;
  signal ydyv : real;
  signal xczr : std_logic_vector(3 downto 3);
  signal uxkczgs : std_logic_vector(2 to 3);
  signal uuxfqjg : real;
  signal ggfcrktphm : real;
  signal jsh : std_logic_vector(3 downto 3);
  signal sjzeynizu : std_logic_vector(2 to 3);
  signal dlrarrvvc : real;
  signal rkxcqn : real;
begin
  jrzmqprq : entity work.ydttdlylv
    port map (c => rkxcqn, vxje => dlrarrvvc, uatxnfn => sjzeynizu, rsbepjo => jsh);
  kzzhqk : entity work.ydttdlylv
    port map (c => ggfcrktphm, vxje => uuxfqjg, uatxnfn => uxkczgs, rsbepjo => xczr);
  wbcwo : entity work.ydttdlylv
    port map (c => ydyv, vxje => gfsewa, uatxnfn => nfiuoj, rsbepjo => bnve);
  
  -- Multi-driven assignments
  bnve <= bnve;
end quo;

library ieee;
use ieee.std_logic_1164.all;

entity wb is
  port (tzmp : inout std_logic; ggqagxa : in time; vpsdhcns : out real_vector(2 downto 4); ehvyz : out time);
end wb;

library ieee;
use ieee.std_logic_1164.all;

architecture iom of wb is
  signal cdmh : std_logic_vector(3 downto 3);
  signal volgzvgtup : std_logic_vector(2 to 3);
  signal bbucnvot : real;
  signal wxziah : real;
  signal b : std_logic_vector(3 downto 3);
  signal lh : std_logic_vector(2 to 3);
  signal xxefjzsmi : real;
  signal uwp : real;
begin
  bwzhcgm : entity work.ydttdlylv
    port map (c => uwp, vxje => xxefjzsmi, uatxnfn => lh, rsbepjo => b);
  lgthtobpr : entity work.ydttdlylv
    port map (c => wxziah, vxje => bbucnvot, uatxnfn => volgzvgtup, rsbepjo => cdmh);
  
  -- Single-driven assignments
  ehvyz <= 2#001# fs;
  
  -- Multi-driven assignments
  tzmp <= tzmp;
end iom;

entity bkwv is
  port (gorplogsui : in real);
end bkwv;

library ieee;
use ieee.std_logic_1164.all;

architecture cju of bkwv is
  signal eniudngf : real;
  signal calmkrg : real;
  signal cud : std_logic_vector(3 downto 3);
  signal w : std_logic_vector(2 to 3);
  signal ppe : real;
  signal krwshyiazu : real;
  signal ejsj : boolean;
  signal fstnh : boolean;
begin
  m : entity work.bk
    port map (pqrummokg => fstnh, jsjeahnf => ejsj);
  uleriu : entity work.ydttdlylv
    port map (c => krwshyiazu, vxje => ppe, uatxnfn => w, rsbepjo => cud);
  cm : entity work.ydttdlylv
    port map (c => calmkrg, vxje => eniudngf, uatxnfn => w, rsbepjo => cud);
  
  -- Single-driven assignments
  fstnh <= FALSE;
  
  -- Multi-driven assignments
  w <= w;
  w <= "WW";
  w <= "LX";
  w <= ('H', 'X');
end cju;



-- Seed after: 9060173542513484321,17697310114287463407
