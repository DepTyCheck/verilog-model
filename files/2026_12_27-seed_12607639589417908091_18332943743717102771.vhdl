-- Seed: 12607639589417908091,18332943743717102771

entity szurwntigj is
  port (xin : buffer real; xqdkbg : in time; rdzyyrz : buffer real; mcmqgji : in string(3 to 5));
end szurwntigj;

architecture gxyf of szurwntigj is
  
begin
  
end gxyf;

library ieee;
use ieee.std_logic_1164.all;

entity tws is
  port (pkxpssmbqy : linkage std_logic; ym : out integer; yiposrf : inout time; xj : out std_logic);
end tws;

architecture twrgf of tws is
  signal bqbcunz : string(3 to 5);
  signal dwyzd : real;
  signal ke : real;
  signal juraduqtp : string(3 to 5);
  signal eceq : real;
  signal lnvyrhdg : real;
begin
  qnxwb : entity work.szurwntigj
    port map (xin => lnvyrhdg, xqdkbg => yiposrf, rdzyyrz => eceq, mcmqgji => juraduqtp);
  phlhrocku : entity work.szurwntigj
    port map (xin => ke, xqdkbg => yiposrf, rdzyyrz => dwyzd, mcmqgji => bqbcunz);
  
  -- Single-driven assignments
  bqbcunz <= juraduqtp;
  yiposrf <= 0 sec;
end twrgf;

library ieee;
use ieee.std_logic_1164.all;

entity pvktbuxf is
  port (bbqaftk : buffer std_logic_vector(4 to 2));
end pvktbuxf;

library ieee;
use ieee.std_logic_1164.all;

architecture evk of pvktbuxf is
  signal tannb : std_logic;
  signal iagfttc : integer;
  signal wn : std_logic;
  signal qrlq : string(3 to 5);
  signal xctyiwi : real;
  signal cdqjop : time;
  signal cxjywqfbkz : real;
begin
  wvphwpzbj : entity work.szurwntigj
    port map (xin => cxjywqfbkz, xqdkbg => cdqjop, rdzyyrz => xctyiwi, mcmqgji => qrlq);
  rnf : entity work.tws
    port map (pkxpssmbqy => wn, ym => iagfttc, yiposrf => cdqjop, xj => tannb);
  
  -- Single-driven assignments
  qrlq <= qrlq;
  
  -- Multi-driven assignments
  bbqaftk <= bbqaftk;
  bbqaftk <= bbqaftk;
  bbqaftk <= bbqaftk;
  tannb <= wn;
end evk;



-- Seed after: 6473026277035101573,18332943743717102771
