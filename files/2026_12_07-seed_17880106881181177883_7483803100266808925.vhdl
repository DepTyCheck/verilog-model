-- Seed: 17880106881181177883,7483803100266808925

library ieee;
use ieee.std_logic_1164.all;

entity prxws is
  port (xzaztmujrm : linkage time; es : in time; klvhgfvv : in integer; e : in std_logic);
end prxws;

architecture lndr of prxws is
  
begin
  
end lndr;

library ieee;
use ieee.std_logic_1164.all;

entity hiqim is
  port (ctdogwvm : out time; c : in std_logic; pjhyr : inout std_logic_vector(3 downto 3));
end hiqim;

library ieee;
use ieee.std_logic_1164.all;

architecture m of hiqim is
  signal jcibuiw : std_logic;
  signal qzk : time;
  signal p : std_logic;
  signal mp : integer;
  signal qtnwjxuzqu : time;
  signal muyitrud : integer;
  signal kuug : time;
begin
  pqwzeotv : entity work.prxws
    port map (xzaztmujrm => ctdogwvm, es => kuug, klvhgfvv => muyitrud, e => c);
  flcuvnqcpi : entity work.prxws
    port map (xzaztmujrm => qtnwjxuzqu, es => qtnwjxuzqu, klvhgfvv => mp, e => p);
  gpjp : entity work.prxws
    port map (xzaztmujrm => qzk, es => ctdogwvm, klvhgfvv => muyitrud, e => jcibuiw);
  
  -- Multi-driven assignments
  pjhyr <= pjhyr;
  pjhyr <= (others => 'W');
end m;

entity xwhpbmvcc is
  port (pdhoeib : inout time);
end xwhpbmvcc;

library ieee;
use ieee.std_logic_1164.all;

architecture cwekuezh of xwhpbmvcc is
  signal tpvphrvgn : std_logic;
  signal uvfyy : std_logic;
  signal ftix : integer;
  signal gon : time;
  signal xokahrojjt : std_logic;
  signal panzyfkq : integer;
  signal gcvzlnal : time;
begin
  tci : entity work.prxws
    port map (xzaztmujrm => gcvzlnal, es => pdhoeib, klvhgfvv => panzyfkq, e => xokahrojjt);
  qh : entity work.prxws
    port map (xzaztmujrm => gon, es => pdhoeib, klvhgfvv => ftix, e => uvfyy);
  h : entity work.prxws
    port map (xzaztmujrm => pdhoeib, es => pdhoeib, klvhgfvv => ftix, e => tpvphrvgn);
  
  -- Single-driven assignments
  ftix <= panzyfkq;
  panzyfkq <= 31;
  
  -- Multi-driven assignments
  tpvphrvgn <= xokahrojjt;
  uvfyy <= xokahrojjt;
  xokahrojjt <= '1';
end cwekuezh;

entity mv is
  port (agu : in integer; wex : in character);
end mv;

library ieee;
use ieee.std_logic_1164.all;

architecture yoroqxjpqx of mv is
  signal uwkjdfdfpx : std_logic_vector(3 downto 3);
  signal orgloz : std_logic;
  signal tim : time;
begin
  maziqfmfv : entity work.hiqim
    port map (ctdogwvm => tim, c => orgloz, pjhyr => uwkjdfdfpx);
  
  -- Multi-driven assignments
  orgloz <= orgloz;
  orgloz <= orgloz;
  orgloz <= orgloz;
  uwkjdfdfpx <= uwkjdfdfpx;
end yoroqxjpqx;



-- Seed after: 13060376444504666400,7483803100266808925
