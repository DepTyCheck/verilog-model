-- Seed: 15095750100424809631,7483803100266808925

entity mm is
  port (arfgvu : buffer real; wxljslnge : buffer integer; zeasfp : out real; wst : in integer_vector(3 downto 2));
end mm;

architecture qthghc of mm is
  
begin
  -- Single-driven assignments
  zeasfp <= zeasfp;
  wxljslnge <= wxljslnge;
end qthghc;

library ieee;
use ieee.std_logic_1164.all;

entity ywfcap is
  port (ttgzefywnu : buffer real; jvrnk : buffer time; hszmvmm : inout std_logic; pppky : inout std_logic_vector(2 to 3));
end ywfcap;

architecture eueyyqilj of ywfcap is
  signal ctsws : integer_vector(3 downto 2);
  signal haalyqnppu : real;
  signal lmbnhudop : integer;
  signal hsztp : real;
  signal bpvnppjsru : integer;
  signal wevpv : real;
  signal bin : integer_vector(3 downto 2);
  signal hv : real;
  signal mtbgmsu : integer;
  signal ttth : real;
begin
  ol : entity work.mm
    port map (arfgvu => ttth, wxljslnge => mtbgmsu, zeasfp => hv, wst => bin);
  tyffiukp : entity work.mm
    port map (arfgvu => wevpv, wxljslnge => bpvnppjsru, zeasfp => hsztp, wst => bin);
  zlq : entity work.mm
    port map (arfgvu => ttgzefywnu, wxljslnge => lmbnhudop, zeasfp => haalyqnppu, wst => ctsws);
  
  -- Single-driven assignments
  jvrnk <= jvrnk;
  bin <= (8#3_4_6_3#, 0_1_0_4);
  
  -- Multi-driven assignments
  pppky <= ('1', 'X');
  pppky <= ('X', 'W');
  pppky <= ('1', 'Z');
end eueyyqilj;



-- Seed after: 15073731561571547980,7483803100266808925
