-- Seed: 8875237596167138184,2367547912866441307

library ieee;
use ieee.std_logic_1164.all;

entity ihuouqx is
  port (rifc : linkage time; oky : buffer boolean_vector(4 to 3); xvht : inout std_logic_vector(4 downto 1));
end ihuouqx;

architecture bn of ihuouqx is
  
begin
  -- Single-driven assignments
  oky <= oky;
  
  -- Multi-driven assignments
  xvht <= ('X', 'U', 'U', '0');
  xvht <= xvht;
  xvht <= xvht;
  xvht <= ('W', '1', 'W', 'X');
end bn;

library ieee;
use ieee.std_logic_1164.all;

entity vdlxl is
  port (s : in time; rkd : inout severity_level; ymyjetftvh : linkage std_logic_vector(0 to 4));
end vdlxl;

library ieee;
use ieee.std_logic_1164.all;

architecture v of vdlxl is
  signal gocxah : std_logic_vector(4 downto 1);
  signal f : boolean_vector(4 to 3);
  signal wazlolyzbu : time;
  signal oalckhwh : std_logic_vector(4 downto 1);
  signal cvnkein : boolean_vector(4 to 3);
  signal yu : time;
begin
  lmxsm : entity work.ihuouqx
    port map (rifc => yu, oky => cvnkein, xvht => oalckhwh);
  oxujnkm : entity work.ihuouqx
    port map (rifc => wazlolyzbu, oky => f, xvht => gocxah);
end v;

entity bav is
  port (zlj : buffer real);
end bav;

architecture po of bav is
  
begin
  
end po;



-- Seed after: 15978569755594646783,2367547912866441307
