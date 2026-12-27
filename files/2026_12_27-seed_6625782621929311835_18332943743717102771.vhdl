-- Seed: 6625782621929311835,18332943743717102771

entity rptr is
  port (cdxsjzvbp : buffer real; a : linkage time_vector(0 to 4); g : linkage real; ensenbh : linkage severity_level);
end rptr;

architecture nkglajv of rptr is
  
begin
  
end nkglajv;

library ieee;
use ieee.std_logic_1164.all;

entity rykogiojlo is
  port (cyrnt : out std_logic_vector(4 downto 0); fjutrbcqsp : in integer; oeoc : inout time);
end rykogiojlo;

architecture jywbgnyp of rykogiojlo is
  signal vnvatibib : severity_level;
  signal ordjuvk : real;
  signal k : time_vector(0 to 4);
  signal wc : real;
  signal tihoncgnp : severity_level;
  signal wnubm : real;
  signal oxmnzwogho : time_vector(0 to 4);
  signal ah : real;
  signal n : severity_level;
  signal cqedj : real;
  signal ey : time_vector(0 to 4);
  signal ae : real;
  signal dj : severity_level;
  signal kwtqhr : real;
  signal lsyetzocu : time_vector(0 to 4);
  signal xf : real;
begin
  wozbmyihmy : entity work.rptr
    port map (cdxsjzvbp => xf, a => lsyetzocu, g => kwtqhr, ensenbh => dj);
  xbp : entity work.rptr
    port map (cdxsjzvbp => ae, a => ey, g => cqedj, ensenbh => n);
  ykfluo : entity work.rptr
    port map (cdxsjzvbp => ah, a => oxmnzwogho, g => wnubm, ensenbh => tihoncgnp);
  bqsxkhg : entity work.rptr
    port map (cdxsjzvbp => wc, a => k, g => ordjuvk, ensenbh => vnvatibib);
  
  -- Multi-driven assignments
  cyrnt <= ('0', '1', 'U', 'Z', 'U');
  cyrnt <= ('U', 'W', 'Z', 'X', 'L');
end jywbgnyp;

entity z is
  port (yisozeqqk : linkage integer; vgzxqh : in real_vector(4 to 1));
end z;

library ieee;
use ieee.std_logic_1164.all;

architecture nr of z is
  signal gbdnwhlz : severity_level;
  signal l : real;
  signal wgyx : time_vector(0 to 4);
  signal o : real;
  signal pybwuyt : time;
  signal dypi : integer;
  signal vpykkqp : std_logic_vector(4 downto 0);
begin
  xamqvall : entity work.rykogiojlo
    port map (cyrnt => vpykkqp, fjutrbcqsp => dypi, oeoc => pybwuyt);
  ahpoqokokn : entity work.rptr
    port map (cdxsjzvbp => o, a => wgyx, g => l, ensenbh => gbdnwhlz);
  
  -- Single-driven assignments
  dypi <= 3;
  
  -- Multi-driven assignments
  vpykkqp <= vpykkqp;
  vpykkqp <= ('-', 'X', 'H', '0', 'Z');
end nr;

library ieee;
use ieee.std_logic_1164.all;

entity kkxnobaq is
  port (ksezooyv : out severity_level; fmataua : inout std_logic);
end kkxnobaq;

architecture piunaixb of kkxnobaq is
  signal wruhyn : real_vector(4 to 1);
  signal lw : integer;
  signal vyoeyvvdl : real_vector(4 to 1);
  signal zfty : integer;
begin
  waw : entity work.z
    port map (yisozeqqk => zfty, vgzxqh => vyoeyvvdl);
  itpoba : entity work.z
    port map (yisozeqqk => lw, vgzxqh => wruhyn);
  
  -- Single-driven assignments
  vyoeyvvdl <= vyoeyvvdl;
  ksezooyv <= WARNING;
  
  -- Multi-driven assignments
  fmataua <= 'U';
  fmataua <= 'X';
end piunaixb;



-- Seed after: 353729426518156178,18332943743717102771
