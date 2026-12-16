-- Seed: 10860325001367125465,10850445930471280403

entity mglqm is
  port (mifabp : out integer_vector(0 to 2));
end mglqm;

architecture as of mglqm is
  
begin
  -- Single-driven assignments
  mifabp <= (3_1_0_4, 2_2, 16#A_9#);
end as;

entity tfrpynmpam is
  port (cyyetw : in integer; mg : in bit_vector(3 downto 1));
end tfrpynmpam;

architecture utepzyc of tfrpynmpam is
  
begin
  
end utepzyc;

library ieee;
use ieee.std_logic_1164.all;

entity oztrxbi is
  port (liosxutkj : buffer std_logic; nyexenkw : linkage real; bkp : linkage real_vector(3 downto 1); txhjirmvi : inout character);
end oztrxbi;

architecture hsrjszk of oztrxbi is
  signal ynqk : integer_vector(0 to 2);
  signal jgldhmwweo : integer_vector(0 to 2);
  signal motnspafwf : integer_vector(0 to 2);
begin
  bhmwl : entity work.mglqm
    port map (mifabp => motnspafwf);
  dmeg : entity work.mglqm
    port map (mifabp => jgldhmwweo);
  jxjbgiomt : entity work.mglqm
    port map (mifabp => ynqk);
  
  -- Single-driven assignments
  txhjirmvi <= 'c';
end hsrjszk;



-- Seed after: 9641106504542039992,10850445930471280403
