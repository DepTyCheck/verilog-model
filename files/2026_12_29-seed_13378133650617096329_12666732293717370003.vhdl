-- Seed: 13378133650617096329,12666732293717370003

entity nrlru is
  port (dda : in boolean; jat : in real; uwbocc : buffer real);
end nrlru;

architecture omndjis of nrlru is
  
begin
  -- Single-driven assignments
  uwbocc <= 2#01010.0_0_1_1#;
end omndjis;

entity oqdr is
  port (ggqp : inout real);
end oqdr;

architecture suswadx of oqdr is
  signal r : real;
  signal fewgscokrb : boolean;
  signal aqc : real;
  signal wzcfmw : boolean;
  signal nx : real;
  signal co : boolean;
  signal nhelbewmbl : boolean;
begin
  h : entity work.nrlru
    port map (dda => nhelbewmbl, jat => ggqp, uwbocc => ggqp);
  kehytlz : entity work.nrlru
    port map (dda => co, jat => ggqp, uwbocc => nx);
  wsai : entity work.nrlru
    port map (dda => wzcfmw, jat => ggqp, uwbocc => aqc);
  uvsn : entity work.nrlru
    port map (dda => fewgscokrb, jat => r, uwbocc => r);
  
  -- Single-driven assignments
  co <= FALSE;
  fewgscokrb <= nhelbewmbl;
  wzcfmw <= FALSE;
  nhelbewmbl <= TRUE;
end suswadx;

entity acyoifby is
  port (fwhjtgcja : in real);
end acyoifby;

architecture muqlzmy of acyoifby is
  signal qa : real;
  signal x : real;
  signal b : real;
  signal awbtj : boolean;
begin
  v : entity work.nrlru
    port map (dda => awbtj, jat => b, uwbocc => x);
  fzpbnxu : entity work.oqdr
    port map (ggqp => qa);
  
  -- Single-driven assignments
  awbtj <= TRUE;
  b <= qa;
end muqlzmy;



-- Seed after: 7290259737546174929,12666732293717370003
