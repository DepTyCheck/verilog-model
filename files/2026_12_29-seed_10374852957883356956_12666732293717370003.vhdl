-- Seed: 10374852957883356956,12666732293717370003

library ieee;
use ieee.std_logic_1164.all;

entity begrnb is
  port (cecplcv : inout std_logic_vector(0 to 2); egmo : inout real; reydbm : linkage time);
end begrnb;

architecture ypwggdj of begrnb is
  
begin
  -- Single-driven assignments
  egmo <= 8#4_1.011#;
  
  -- Multi-driven assignments
  cecplcv <= cecplcv;
end ypwggdj;

library ieee;
use ieee.std_logic_1164.all;

entity dzwuriiy is
  port (gst : in severity_level; ndia : buffer std_logic; ozn : out real);
end dzwuriiy;

library ieee;
use ieee.std_logic_1164.all;

architecture xccvc of dzwuriiy is
  signal umfharn : time;
  signal t : real;
  signal zwbodgzi : time;
  signal wm : real;
  signal e : time;
  signal amerorpq : std_logic_vector(0 to 2);
begin
  cjsb : entity work.begrnb
    port map (cecplcv => amerorpq, egmo => ozn, reydbm => e);
  qxmswijq : entity work.begrnb
    port map (cecplcv => amerorpq, egmo => wm, reydbm => zwbodgzi);
  aly : entity work.begrnb
    port map (cecplcv => amerorpq, egmo => t, reydbm => umfharn);
  
  -- Multi-driven assignments
  ndia <= 'L';
  amerorpq <= ('0', '1', '0');
end xccvc;



-- Seed after: 17136889575172329398,12666732293717370003
