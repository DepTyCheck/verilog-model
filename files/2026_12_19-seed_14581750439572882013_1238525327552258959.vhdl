-- Seed: 14581750439572882013,1238525327552258959

library ieee;
use ieee.std_logic_1164.all;

entity fhgvwzvp is
  port (hc : out time; knybhs : in std_logic_vector(2 to 2); edl : inout real; v : out std_logic);
end fhgvwzvp;

architecture vwh of fhgvwzvp is
  
begin
  -- Single-driven assignments
  edl <= 8#2_1_6_4_7.1#;
  hc <= 1 hr;
  
  -- Multi-driven assignments
  v <= v;
  v <= '0';
  v <= 'W';
end vwh;

library ieee;
use ieee.std_logic_1164.all;

entity zhxl is
  port (tul : buffer std_logic_vector(2 to 4); fqird : in std_logic);
end zhxl;

library ieee;
use ieee.std_logic_1164.all;

architecture czuagaygrw of zhxl is
  signal twslqxl : std_logic;
  signal dgk : real;
  signal esnqnwfcja : std_logic_vector(2 to 2);
  signal apqhgahszr : time;
  signal kgcgapmi : real;
  signal mwhaifgjnb : std_logic_vector(2 to 2);
  signal vqqebly : time;
  signal obyy : real;
  signal eoycwvsf : time;
  signal yrfvoer : std_logic;
  signal ycyjkvtl : real;
  signal qbbwo : std_logic_vector(2 to 2);
  signal zxph : time;
begin
  lytkiz : entity work.fhgvwzvp
    port map (hc => zxph, knybhs => qbbwo, edl => ycyjkvtl, v => yrfvoer);
  fchtvhhka : entity work.fhgvwzvp
    port map (hc => eoycwvsf, knybhs => qbbwo, edl => obyy, v => yrfvoer);
  fxw : entity work.fhgvwzvp
    port map (hc => vqqebly, knybhs => mwhaifgjnb, edl => kgcgapmi, v => yrfvoer);
  mehckwuoh : entity work.fhgvwzvp
    port map (hc => apqhgahszr, knybhs => esnqnwfcja, edl => dgk, v => twslqxl);
end czuagaygrw;

entity xsal is
  port (ud : in real);
end xsal;

library ieee;
use ieee.std_logic_1164.all;

architecture kpyf of xsal is
  signal biaayvy : std_logic;
  signal otnlfty : real;
  signal pf : time;
  signal b : real;
  signal kzawxyo : std_logic_vector(2 to 2);
  signal f : time;
  signal plaoh : std_logic;
  signal zzvrbdvmy : std_logic_vector(2 to 4);
begin
  jxeoz : entity work.zhxl
    port map (tul => zzvrbdvmy, fqird => plaoh);
  qzltechjly : entity work.fhgvwzvp
    port map (hc => f, knybhs => kzawxyo, edl => b, v => plaoh);
  dtbqwpja : entity work.fhgvwzvp
    port map (hc => pf, knybhs => kzawxyo, edl => otnlfty, v => biaayvy);
  hzfjz : entity work.zhxl
    port map (tul => zzvrbdvmy, fqird => plaoh);
  
  -- Multi-driven assignments
  zzvrbdvmy <= "X0X";
  zzvrbdvmy <= "-UZ";
end kpyf;



-- Seed after: 17537574552726773736,1238525327552258959
