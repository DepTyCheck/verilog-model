-- Seed: 4969959600449097526,5375405236294463907

library ieee;
use ieee.std_logic_1164.all;

entity uccqtk is
  port ( xyejei : buffer real_vector(2 to 3)
  ; cocxruneo : inout time_vector(2 downto 0)
  ; lzgwmz : buffer std_logic
  ; vkgwmrjcgz : in std_logic_vector(4 downto 3)
  );
end uccqtk;

architecture fjazsz of uccqtk is
  
begin
  -- Single-driven assignments
  cocxruneo <= cocxruneo;
  
  -- Multi-driven assignments
  lzgwmz <= '0';
  lzgwmz <= 'Z';
end fjazsz;

entity dejg is
  port (pappqawq : out real; uscogygbqw : inout integer);
end dejg;

library ieee;
use ieee.std_logic_1164.all;

architecture dgdlz of dejg is
  signal gbjpflkoq : std_logic;
  signal uzagnnlw : time_vector(2 downto 0);
  signal jjbx : real_vector(2 to 3);
  signal gxqqw : std_logic_vector(4 downto 3);
  signal jpriqgcyb : time_vector(2 downto 0);
  signal bwpejgjg : real_vector(2 to 3);
  signal s : std_logic;
  signal wqdmptspr : time_vector(2 downto 0);
  signal nv : real_vector(2 to 3);
  signal dzbt : std_logic_vector(4 downto 3);
  signal g : std_logic;
  signal fa : time_vector(2 downto 0);
  signal liqrqhjtne : real_vector(2 to 3);
begin
  didpr : entity work.uccqtk
    port map (xyejei => liqrqhjtne, cocxruneo => fa, lzgwmz => g, vkgwmrjcgz => dzbt);
  dx : entity work.uccqtk
    port map (xyejei => nv, cocxruneo => wqdmptspr, lzgwmz => s, vkgwmrjcgz => dzbt);
  z : entity work.uccqtk
    port map (xyejei => bwpejgjg, cocxruneo => jpriqgcyb, lzgwmz => g, vkgwmrjcgz => gxqqw);
  k : entity work.uccqtk
    port map (xyejei => jjbx, cocxruneo => uzagnnlw, lzgwmz => gbjpflkoq, vkgwmrjcgz => dzbt);
  
  -- Single-driven assignments
  uscogygbqw <= uscogygbqw;
  pappqawq <= pappqawq;
  
  -- Multi-driven assignments
  gxqqw <= "1W";
end dgdlz;

library ieee;
use ieee.std_logic_1164.all;

entity vozcadf is
  port (lkht : buffer character; rheg : linkage std_logic_vector(0 downto 1); dogqj : buffer std_logic_vector(0 downto 4); nodkvdau : out integer);
end vozcadf;

library ieee;
use ieee.std_logic_1164.all;

architecture h of vozcadf is
  signal bhhhrdropc : integer;
  signal fsl : real;
  signal iqlr : real;
  signal pwkxaikwg : time_vector(2 downto 0);
  signal an : real_vector(2 to 3);
  signal peobjlp : std_logic_vector(4 downto 3);
  signal pwgqth : std_logic;
  signal ttfr : time_vector(2 downto 0);
  signal pyikvxpx : real_vector(2 to 3);
begin
  vmj : entity work.uccqtk
    port map (xyejei => pyikvxpx, cocxruneo => ttfr, lzgwmz => pwgqth, vkgwmrjcgz => peobjlp);
  l : entity work.uccqtk
    port map (xyejei => an, cocxruneo => pwkxaikwg, lzgwmz => pwgqth, vkgwmrjcgz => peobjlp);
  x : entity work.dejg
    port map (pappqawq => iqlr, uscogygbqw => nodkvdau);
  zjjzvxz : entity work.dejg
    port map (pappqawq => fsl, uscogygbqw => bhhhrdropc);
  
  -- Multi-driven assignments
  dogqj <= (others => '0');
  pwgqth <= '0';
  dogqj <= dogqj;
  dogqj <= "";
end h;



-- Seed after: 11381654509557415044,5375405236294463907
