-- Seed: 9594131834715719974,3863183390627224675

library ieee;
use ieee.std_logic_1164.all;

entity ltnxedfpm is
  port (qcpys : out std_logic; hs : out std_logic; hyh : buffer integer);
end ltnxedfpm;

architecture udtvm of ltnxedfpm is
  
begin
  -- Single-driven assignments
  hyh <= hyh;
  
  -- Multi-driven assignments
  qcpys <= 'L';
  qcpys <= hs;
  hs <= 'Z';
end udtvm;

entity w is
  port (zirntdzpem : buffer bit; vrdftgkg : linkage time);
end w;

library ieee;
use ieee.std_logic_1164.all;

architecture grqdcknq of w is
  signal kp : integer;
  signal zoqyxa : std_logic;
  signal xwusgsyjx : std_logic;
  signal bxrnxh : integer;
  signal xqdbycqr : std_logic;
  signal vhyty : integer;
  signal rlvjpw : std_logic;
begin
  rh : entity work.ltnxedfpm
    port map (qcpys => rlvjpw, hs => rlvjpw, hyh => vhyty);
  xgsv : entity work.ltnxedfpm
    port map (qcpys => rlvjpw, hs => xqdbycqr, hyh => bxrnxh);
  x : entity work.ltnxedfpm
    port map (qcpys => xwusgsyjx, hs => zoqyxa, hyh => kp);
  
  -- Single-driven assignments
  zirntdzpem <= '0';
  
  -- Multi-driven assignments
  rlvjpw <= 'Z';
end grqdcknq;

entity gaqgo is
  port (ktkf : inout integer; am : inout time_vector(2 to 1); vbwuvq : in boolean_vector(1 to 2));
end gaqgo;

library ieee;
use ieee.std_logic_1164.all;

architecture azj of gaqgo is
  signal atbbfa : time;
  signal fmuurevua : bit;
  signal sr : integer;
  signal qqlwt : std_logic;
  signal mdfkkcjry : std_logic;
begin
  cbrdoenr : entity work.ltnxedfpm
    port map (qcpys => mdfkkcjry, hs => qqlwt, hyh => sr);
  nutzv : entity work.w
    port map (zirntdzpem => fmuurevua, vrdftgkg => atbbfa);
  hoddyzg : entity work.ltnxedfpm
    port map (qcpys => qqlwt, hs => mdfkkcjry, hyh => ktkf);
  
  -- Single-driven assignments
  am <= (others => 0 ns);
  
  -- Multi-driven assignments
  mdfkkcjry <= mdfkkcjry;
  mdfkkcjry <= mdfkkcjry;
  mdfkkcjry <= qqlwt;
end azj;



-- Seed after: 15322096385243715959,3863183390627224675
