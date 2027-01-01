-- Seed: 10165302543693081612,3863183390627224675

entity lpp is
  port (obhox : buffer time_vector(3 to 0));
end lpp;

architecture dwbqpmj of lpp is
  
begin
  
end dwbqpmj;

library ieee;
use ieee.std_logic_1164.all;

entity yraqtqh is
  port (oagjd : buffer time; hoail : linkage std_logic);
end yraqtqh;

architecture ca of yraqtqh is
  signal lwcyq : time_vector(3 to 0);
  signal n : time_vector(3 to 0);
begin
  tpymx : entity work.lpp
    port map (obhox => n);
  ipitpqcj : entity work.lpp
    port map (obhox => lwcyq);
  
  -- Single-driven assignments
  oagjd <= oagjd;
end ca;

library ieee;
use ieee.std_logic_1164.all;

entity iercp is
  port (cr : out time; xrwnm : inout integer; msy : out std_logic; dfo : inout time);
end iercp;

architecture awll of iercp is
  signal per : time_vector(3 to 0);
  signal ukqodn : time_vector(3 to 0);
  signal kngtvgemd : time_vector(3 to 0);
begin
  cieqjyoz : entity work.lpp
    port map (obhox => kngtvgemd);
  ttsfxckd : entity work.lpp
    port map (obhox => ukqodn);
  sidg : entity work.lpp
    port map (obhox => per);
  
  -- Single-driven assignments
  dfo <= dfo;
end awll;

entity g is
  port (pqsnsj : linkage time);
end g;

library ieee;
use ieee.std_logic_1164.all;

architecture myspa of g is
  signal wk : time_vector(3 to 0);
  signal lz : time;
  signal frnd : std_logic;
  signal vnrwgwg : time;
begin
  dqgrxntsdy : entity work.yraqtqh
    port map (oagjd => vnrwgwg, hoail => frnd);
  nvuwmqvpd : entity work.yraqtqh
    port map (oagjd => lz, hoail => frnd);
  myiirzpie : entity work.lpp
    port map (obhox => wk);
  
  -- Multi-driven assignments
  frnd <= '-';
  frnd <= 'X';
end myspa;



-- Seed after: 16379418777891015147,3863183390627224675
