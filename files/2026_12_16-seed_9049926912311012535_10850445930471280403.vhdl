-- Seed: 9049926912311012535,10850445930471280403

entity wrpylrb is
  port (lywfxlsll : out time; pep : inout boolean_vector(0 downto 2); xevtmpjfb : out bit);
end wrpylrb;

architecture orojsgwgf of wrpylrb is
  
begin
  -- Single-driven assignments
  xevtmpjfb <= '0';
  lywfxlsll <= 4_4_1_3.0022 ns;
  pep <= (others => TRUE);
end orojsgwgf;

entity kr is
  port (bde : out time);
end kr;

architecture slglx of kr is
  signal wvkrp : bit;
  signal upvdplr : boolean_vector(0 downto 2);
  signal psp : time;
  signal rwurclj : bit;
  signal fl : boolean_vector(0 downto 2);
  signal bdvkmhjt : bit;
  signal fabhjqg : boolean_vector(0 downto 2);
  signal smx : time;
  signal r : bit;
  signal tlwm : boolean_vector(0 downto 2);
  signal ou : time;
begin
  ly : entity work.wrpylrb
    port map (lywfxlsll => ou, pep => tlwm, xevtmpjfb => r);
  oi : entity work.wrpylrb
    port map (lywfxlsll => smx, pep => fabhjqg, xevtmpjfb => bdvkmhjt);
  fekdfpctqa : entity work.wrpylrb
    port map (lywfxlsll => bde, pep => fl, xevtmpjfb => rwurclj);
  rvbovnvm : entity work.wrpylrb
    port map (lywfxlsll => psp, pep => upvdplr, xevtmpjfb => wvkrp);
end slglx;

entity dmtppueinz is
  port (doixjc : buffer time_vector(0 downto 4); whwaagykb : buffer time; mqosmrzanv : linkage time; vfkygjyb : out bit);
end dmtppueinz;

architecture g of dmtppueinz is
  signal flekcjwx : bit;
  signal xsokla : boolean_vector(0 downto 2);
  signal qkh : bit;
  signal rb : boolean_vector(0 downto 2);
  signal ndy : time;
  signal wc : boolean_vector(0 downto 2);
  signal jxbskv : time;
begin
  xmvdlo : entity work.wrpylrb
    port map (lywfxlsll => jxbskv, pep => wc, xevtmpjfb => vfkygjyb);
  he : entity work.wrpylrb
    port map (lywfxlsll => ndy, pep => rb, xevtmpjfb => qkh);
  vypwqisw : entity work.wrpylrb
    port map (lywfxlsll => whwaagykb, pep => xsokla, xevtmpjfb => flekcjwx);
  
  -- Single-driven assignments
  doixjc <= (others => 0 ns);
end g;



-- Seed after: 9678299243302613908,10850445930471280403
