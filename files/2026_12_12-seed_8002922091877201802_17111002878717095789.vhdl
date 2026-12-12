-- Seed: 8002922091877201802,17111002878717095789

library ieee;
use ieee.std_logic_1164.all;

entity tpwklzq is
  port (krved : buffer integer; q : linkage std_logic; ta : inout boolean; mmqxcmsfn : linkage integer);
end tpwklzq;

architecture ujuxdmw of tpwklzq is
  
begin
  
end ujuxdmw;

library ieee;
use ieee.std_logic_1164.all;

entity ytazwi is
  port (dlljeqzxrk : inout std_logic_vector(2 to 0));
end ytazwi;

library ieee;
use ieee.std_logic_1164.all;

architecture yahxul of ytazwi is
  signal upfgbmqvg : integer;
  signal hbv : boolean;
  signal czrh : std_logic;
  signal rhlf : integer;
  signal owpgb : integer;
  signal u : boolean;
  signal l : std_logic;
  signal yyexfxjxal : integer;
  signal jxuop : integer;
  signal s : boolean;
  signal xfk : std_logic;
  signal yonilnqu : integer;
begin
  cq : entity work.tpwklzq
    port map (krved => yonilnqu, q => xfk, ta => s, mmqxcmsfn => jxuop);
  cijcln : entity work.tpwklzq
    port map (krved => yyexfxjxal, q => l, ta => u, mmqxcmsfn => owpgb);
  flmbbrbzli : entity work.tpwklzq
    port map (krved => rhlf, q => czrh, ta => hbv, mmqxcmsfn => upfgbmqvg);
  
  -- Multi-driven assignments
  czrh <= 'L';
end yahxul;

entity shx is
  port (wzgjzoklz : inout integer; a : out character; bwbbxn : in bit);
end shx;

library ieee;
use ieee.std_logic_1164.all;

architecture idxpw of shx is
  signal gh : boolean;
  signal qvmcvkfu : std_logic;
  signal affnwpm : integer;
  signal bm : integer;
  signal axzdui : boolean;
  signal yhaiowrtii : std_logic;
  signal trfehgqt : integer;
  signal xj : std_logic_vector(2 to 0);
  signal foeyak : integer;
  signal ywawdb : boolean;
  signal mi : std_logic;
  signal ywvsdt : integer;
begin
  xmzehmiwnf : entity work.tpwklzq
    port map (krved => ywvsdt, q => mi, ta => ywawdb, mmqxcmsfn => foeyak);
  n : entity work.ytazwi
    port map (dlljeqzxrk => xj);
  cea : entity work.tpwklzq
    port map (krved => trfehgqt, q => yhaiowrtii, ta => axzdui, mmqxcmsfn => bm);
  rqkftgtfys : entity work.tpwklzq
    port map (krved => affnwpm, q => qvmcvkfu, ta => gh, mmqxcmsfn => wzgjzoklz);
  
  -- Single-driven assignments
  a <= 'z';
  
  -- Multi-driven assignments
  mi <= mi;
  mi <= 'U';
end idxpw;

library ieee;
use ieee.std_logic_1164.all;

entity b is
  port (udetzykef : buffer std_logic_vector(4 downto 2));
end b;

library ieee;
use ieee.std_logic_1164.all;

architecture vyuyqlqag of b is
  signal hfzpwa : integer;
  signal nhw : boolean;
  signal yiakms : std_logic;
  signal m : integer;
  signal vuiwmqzokn : character;
  signal zdsfpj : integer;
  signal bshda : bit;
  signal mfttixiuk : character;
  signal e : integer;
begin
  lpg : entity work.shx
    port map (wzgjzoklz => e, a => mfttixiuk, bwbbxn => bshda);
  tl : entity work.shx
    port map (wzgjzoklz => zdsfpj, a => vuiwmqzokn, bwbbxn => bshda);
  id : entity work.tpwklzq
    port map (krved => m, q => yiakms, ta => nhw, mmqxcmsfn => hfzpwa);
  
  -- Single-driven assignments
  bshda <= bshda;
  
  -- Multi-driven assignments
  yiakms <= 'H';
  udetzykef <= ('X', 'X', 'X');
end vyuyqlqag;



-- Seed after: 17799133890637385488,17111002878717095789
