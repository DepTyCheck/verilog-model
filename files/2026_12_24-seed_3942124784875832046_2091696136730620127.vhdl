-- Seed: 3942124784875832046,2091696136730620127

entity khlvmrp is
  port (mcrtsjo : inout bit; ovqox : inout character; hlwpgyud : out time);
end khlvmrp;

architecture rwimhmkkkm of khlvmrp is
  
begin
  -- Single-driven assignments
  hlwpgyud <= 3303 fs;
  ovqox <= ovqox;
  mcrtsjo <= mcrtsjo;
end rwimhmkkkm;

entity qqih is
  port (vmifcqw : in time; lrjg : in time; wyzti : linkage time);
end qqih;

architecture pc of qqih is
  signal lrdiqvmvux : time;
  signal ptbtelh : character;
  signal xx : bit;
  signal ogurzpy : time;
  signal fcx : character;
  signal avryud : bit;
  signal wdghn : time;
  signal fn : character;
  signal rugzk : bit;
  signal eqc : time;
  signal vor : character;
  signal rfk : bit;
begin
  xhbl : entity work.khlvmrp
    port map (mcrtsjo => rfk, ovqox => vor, hlwpgyud => eqc);
  qyexmsatp : entity work.khlvmrp
    port map (mcrtsjo => rugzk, ovqox => fn, hlwpgyud => wdghn);
  fnw : entity work.khlvmrp
    port map (mcrtsjo => avryud, ovqox => fcx, hlwpgyud => ogurzpy);
  gcu : entity work.khlvmrp
    port map (mcrtsjo => xx, ovqox => ptbtelh, hlwpgyud => lrdiqvmvux);
end pc;

entity iwvq is
  port (wfqdcs : linkage real; y : out real; bt : buffer real);
end iwvq;

architecture krujxuyfwl of iwvq is
  signal hhxqe : character;
  signal obaacj : bit;
  signal ok : time;
  signal kt : time;
  signal kzvopwydpx : time;
  signal temsba : character;
  signal ksbabawi : bit;
begin
  wisthhtf : entity work.khlvmrp
    port map (mcrtsjo => ksbabawi, ovqox => temsba, hlwpgyud => kzvopwydpx);
  bxcdw : entity work.qqih
    port map (vmifcqw => kzvopwydpx, lrjg => kt, wyzti => ok);
  wmtfvu : entity work.khlvmrp
    port map (mcrtsjo => obaacj, ovqox => hhxqe, hlwpgyud => kt);
  
  -- Single-driven assignments
  bt <= 2#0.10#;
  y <= bt;
end krujxuyfwl;



-- Seed after: 16654867171317140227,2091696136730620127
