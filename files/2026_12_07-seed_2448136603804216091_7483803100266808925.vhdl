-- Seed: 2448136603804216091,7483803100266808925

library ieee;
use ieee.std_logic_1164.all;

entity n is
  port (rfl : linkage std_logic; gjh : inout integer_vector(3 to 0); zjrxpnec : out integer; jaapuzff : buffer integer);
end n;

architecture lwhkqmbi of n is
  
begin
  -- Single-driven assignments
  gjh <= (others => 0);
  zjrxpnec <= 3_1_1_4;
  jaapuzff <= 0;
end lwhkqmbi;

entity vqshphelv is
  port (kw : out time);
end vqshphelv;

library ieee;
use ieee.std_logic_1164.all;

architecture dvxcwbc of vqshphelv is
  signal zibpe : integer;
  signal kjsm : integer;
  signal devd : integer_vector(3 to 0);
  signal nfwdkp : std_logic;
  signal h : integer;
  signal unjlni : integer;
  signal ajzrxz : integer_vector(3 to 0);
  signal q : integer;
  signal fsex : integer;
  signal ojnqnvn : integer_vector(3 to 0);
  signal ifgulak : std_logic;
begin
  bfsoefmdij : entity work.n
    port map (rfl => ifgulak, gjh => ojnqnvn, zjrxpnec => fsex, jaapuzff => q);
  msejz : entity work.n
    port map (rfl => ifgulak, gjh => ajzrxz, zjrxpnec => unjlni, jaapuzff => h);
  qyhrha : entity work.n
    port map (rfl => nfwdkp, gjh => devd, zjrxpnec => kjsm, jaapuzff => zibpe);
  
  -- Single-driven assignments
  kw <= 8#0_6_4.5_0_6_5# ns;
  
  -- Multi-driven assignments
  ifgulak <= 'U';
  ifgulak <= ifgulak;
  ifgulak <= ifgulak;
  ifgulak <= 'U';
end dvxcwbc;



-- Seed after: 8206918958015309763,7483803100266808925
