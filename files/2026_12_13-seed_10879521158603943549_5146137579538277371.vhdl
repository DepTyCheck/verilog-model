-- Seed: 10879521158603943549,5146137579538277371

library ieee;
use ieee.std_logic_1164.all;

entity svcre is
  port (ivgd : inout std_logic_vector(3 to 3); bdsttovv : inout time; lqieu : buffer time);
end svcre;

architecture uqc of svcre is
  
begin
  -- Single-driven assignments
  lqieu <= lqieu;
  bdsttovv <= lqieu;
  
  -- Multi-driven assignments
  ivgd <= (others => '0');
end uqc;

entity wlu is
  port (gpavlpemcj : out integer_vector(1 to 4));
end wlu;

library ieee;
use ieee.std_logic_1164.all;

architecture ofztieftic of wlu is
  signal ufhj : time;
  signal b : time;
  signal bxnoqg : time;
  signal vxk : time;
  signal vptjkcod : std_logic_vector(3 to 3);
  signal v : time;
  signal p : time;
  signal jwhhm : time;
  signal gtv : time;
  signal nhamhlyisy : std_logic_vector(3 to 3);
begin
  zzw : entity work.svcre
    port map (ivgd => nhamhlyisy, bdsttovv => gtv, lqieu => jwhhm);
  bhysjal : entity work.svcre
    port map (ivgd => nhamhlyisy, bdsttovv => p, lqieu => v);
  uuditzjmwt : entity work.svcre
    port map (ivgd => vptjkcod, bdsttovv => vxk, lqieu => bxnoqg);
  zkbnxvujou : entity work.svcre
    port map (ivgd => nhamhlyisy, bdsttovv => b, lqieu => ufhj);
  
  -- Single-driven assignments
  gpavlpemcj <= (16#A47F#, 2#0100#, 42120, 2#0#);
  
  -- Multi-driven assignments
  nhamhlyisy <= nhamhlyisy;
  nhamhlyisy <= nhamhlyisy;
end ofztieftic;

library ieee;
use ieee.std_logic_1164.all;

entity qkpondxig is
  port (p : inout std_logic_vector(3 to 1); locpive : out boolean);
end qkpondxig;

architecture xpsyoiknch of qkpondxig is
  signal eioag : integer_vector(1 to 4);
begin
  cfclh : entity work.wlu
    port map (gpavlpemcj => eioag);
  
  -- Multi-driven assignments
  p <= p;
  p <= (others => '0');
  p <= p;
  p <= p;
end xpsyoiknch;



-- Seed after: 12516096309209342296,5146137579538277371
