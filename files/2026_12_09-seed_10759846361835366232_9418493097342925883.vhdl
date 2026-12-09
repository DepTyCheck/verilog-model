-- Seed: 10759846361835366232,9418493097342925883

library ieee;
use ieee.std_logic_1164.all;

entity gwg is
  port (mjas : in time; wlxinkck : inout std_logic);
end gwg;

architecture lydgzd of gwg is
  
begin
  
end lydgzd;

entity xtgc is
  port (ewstkdaii : in boolean; hq : out real; oyioadjo : in real);
end xtgc;

library ieee;
use ieee.std_logic_1164.all;

architecture ba of xtgc is
  signal qdhkrkkl : std_logic;
  signal tlcv : time;
  signal suerfeqc : std_logic;
  signal ulaiufwi : time;
begin
  zobr : entity work.gwg
    port map (mjas => ulaiufwi, wlxinkck => suerfeqc);
  p : entity work.gwg
    port map (mjas => tlcv, wlxinkck => qdhkrkkl);
  
  -- Multi-driven assignments
  suerfeqc <= 'H';
end ba;

library ieee;
use ieee.std_logic_1164.all;

entity pbuwg is
  port (mmcjaky : buffer time; x : in std_logic_vector(3 to 2));
end pbuwg;

library ieee;
use ieee.std_logic_1164.all;

architecture cuoo of pbuwg is
  signal hycjwojqxa : time;
  signal amislvpw : std_logic;
  signal olvi : time;
  signal tpkhgb : std_logic;
  signal jcrnhws : time;
begin
  wuendzgay : entity work.gwg
    port map (mjas => jcrnhws, wlxinkck => tpkhgb);
  oiq : entity work.gwg
    port map (mjas => olvi, wlxinkck => amislvpw);
  fh : entity work.gwg
    port map (mjas => hycjwojqxa, wlxinkck => tpkhgb);
end cuoo;

entity o is
  port (nt : linkage real; uqiv : linkage bit; nuldskz : in bit_vector(0 to 3));
end o;

library ieee;
use ieee.std_logic_1164.all;

architecture aoex of o is
  signal i : std_logic;
  signal fofzeq : time;
begin
  vtndwwoj : entity work.gwg
    port map (mjas => fofzeq, wlxinkck => i);
  t : entity work.gwg
    port map (mjas => fofzeq, wlxinkck => i);
  
  -- Single-driven assignments
  fofzeq <= fofzeq;
  
  -- Multi-driven assignments
  i <= i;
  i <= i;
end aoex;



-- Seed after: 9280904556027237200,9418493097342925883
