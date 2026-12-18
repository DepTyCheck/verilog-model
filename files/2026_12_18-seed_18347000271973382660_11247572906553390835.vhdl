-- Seed: 18347000271973382660,11247572906553390835

library ieee;
use ieee.std_logic_1164.all;

entity dirvsbug is
  port (pzo : linkage integer; frmkakok : inout real; iccygfo : inout std_logic_vector(2 downto 1));
end dirvsbug;

architecture hcquq of dirvsbug is
  
begin
  -- Single-driven assignments
  frmkakok <= frmkakok;
end hcquq;

library ieee;
use ieee.std_logic_1164.all;

entity frvojlfw is
  port (xlzusanzgc : inout real; qrpfsfii : inout std_logic; fkczvm : inout real_vector(2 downto 3); ijnoam : linkage std_logic_vector(0 downto 0));
end frvojlfw;

library ieee;
use ieee.std_logic_1164.all;

architecture c of frvojlfw is
  signal ltw : real;
  signal mdpwsrcs : integer;
  signal jemllwnvci : std_logic_vector(2 downto 1);
  signal extwv : real;
  signal fvxndgd : integer;
  signal xux : std_logic_vector(2 downto 1);
  signal iu : integer;
begin
  qido : entity work.dirvsbug
    port map (pzo => iu, frmkakok => xlzusanzgc, iccygfo => xux);
  asdk : entity work.dirvsbug
    port map (pzo => fvxndgd, frmkakok => extwv, iccygfo => jemllwnvci);
  ka : entity work.dirvsbug
    port map (pzo => mdpwsrcs, frmkakok => ltw, iccygfo => jemllwnvci);
  
  -- Single-driven assignments
  fkczvm <= (others => 0.0);
  
  -- Multi-driven assignments
  qrpfsfii <= '1';
end c;



-- Seed after: 16664631477694877634,11247572906553390835
