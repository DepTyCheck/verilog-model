-- Seed: 6431745814696828911,1238525327552258959

entity qzlzdmdht is
  port (dj : in real; ltnqzzf : out time);
end qzlzdmdht;

architecture ixyo of qzlzdmdht is
  
begin
  -- Single-driven assignments
  ltnqzzf <= 2.3_0_4 us;
end ixyo;

library ieee;
use ieee.std_logic_1164.all;

entity wzulgwam is
  port (pxveltc : in std_logic; mhcxfskuc : in integer);
end wzulgwam;

architecture bjszh of wzulgwam is
  signal bior : time;
  signal pnu : time;
  signal neeuqws : real;
  signal hlfghjha : time;
  signal qyosmqant : real;
begin
  yzy : entity work.qzlzdmdht
    port map (dj => qyosmqant, ltnqzzf => hlfghjha);
  u : entity work.qzlzdmdht
    port map (dj => neeuqws, ltnqzzf => pnu);
  chzcwlu : entity work.qzlzdmdht
    port map (dj => qyosmqant, ltnqzzf => bior);
  
  -- Single-driven assignments
  qyosmqant <= 0.0_1_2_3;
  neeuqws <= 2#1_1_1.01#;
end bjszh;

library ieee;
use ieee.std_logic_1164.all;

entity y is
  port (qzj : in time; qcdom : linkage std_logic_vector(1 downto 3));
end y;

library ieee;
use ieee.std_logic_1164.all;

architecture djjjco of y is
  signal lzdgaj : time;
  signal q : real;
  signal aks : integer;
  signal okebyk : std_logic;
begin
  obdqjozjrv : entity work.wzulgwam
    port map (pxveltc => okebyk, mhcxfskuc => aks);
  hoirbm : entity work.qzlzdmdht
    port map (dj => q, ltnqzzf => lzdgaj);
  
  -- Single-driven assignments
  aks <= aks;
  q <= q;
  
  -- Multi-driven assignments
  okebyk <= okebyk;
  okebyk <= 'U';
end djjjco;



-- Seed after: 5600431966067191888,1238525327552258959
