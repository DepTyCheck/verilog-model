-- Seed: 16183863839683152651,17111002878717095789

library ieee;
use ieee.std_logic_1164.all;

entity uspojo is
  port (iwhkvvdc : out std_logic; un : linkage real_vector(0 to 2); dbdmifa : buffer time; mftlpc : buffer integer);
end uspojo;

architecture pkknlivzm of uspojo is
  
begin
  -- Single-driven assignments
  mftlpc <= 8#36#;
  dbdmifa <= 8#75.7_7# ms;
  
  -- Multi-driven assignments
  iwhkvvdc <= 'W';
  iwhkvvdc <= 'H';
  iwhkvvdc <= iwhkvvdc;
  iwhkvvdc <= 'X';
end pkknlivzm;

library ieee;
use ieee.std_logic_1164.all;

entity g is
  port (nwcwxqw : buffer integer; iuwb : inout std_logic; dm : inout character; ewavyluivi : inout integer);
end g;

library ieee;
use ieee.std_logic_1164.all;

architecture rephc of g is
  signal ec : time;
  signal xvjk : real_vector(0 to 2);
  signal dhmfqx : std_logic;
  signal chqy : integer;
  signal zmgqnltkia : time;
  signal hdumuvrwkg : real_vector(0 to 2);
  signal wbjyajclvv : std_logic;
  signal uwvmnlt : integer;
  signal jzakx : time;
  signal ln : real_vector(0 to 2);
  signal qikjznry : std_logic;
  signal ysnmurvxy : time;
  signal k : real_vector(0 to 2);
begin
  xfbfss : entity work.uspojo
    port map (iwhkvvdc => iuwb, un => k, dbdmifa => ysnmurvxy, mftlpc => ewavyluivi);
  azecbbf : entity work.uspojo
    port map (iwhkvvdc => qikjznry, un => ln, dbdmifa => jzakx, mftlpc => uwvmnlt);
  tcl : entity work.uspojo
    port map (iwhkvvdc => wbjyajclvv, un => hdumuvrwkg, dbdmifa => zmgqnltkia, mftlpc => chqy);
  gggycyw : entity work.uspojo
    port map (iwhkvvdc => dhmfqx, un => xvjk, dbdmifa => ec, mftlpc => nwcwxqw);
  
  -- Single-driven assignments
  dm <= dm;
  
  -- Multi-driven assignments
  iuwb <= iuwb;
  iuwb <= iuwb;
  dhmfqx <= 'H';
end rephc;



-- Seed after: 14908805249041166097,17111002878717095789
