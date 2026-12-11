# additional examples brms 2

    Code
      print(output, width = Inf)
    Output
      # A tibble: 14 x 18
      # Model:    brmsfit
      # Settings: resolution 500 | 1000 posterior draws
         metric direction  group       estimate conf.low conf.high sig_val type    
         <chr>  <chr>      <fct>          <dbl>    <dbl>     <dbl>   <dbl> <chr>   
       1 nsec   decreasing ametryn       -1.90    -2.21     -1.69     0.01 absolute
       2 nsec   increasing ametryn       NA       NA        NA        0.01 absolute
       3 nsec   decreasing atrazine       0.274   -1.00      0.768    0.01 absolute
       4 nsec   increasing atrazine      NA       NA        NA        0.01 absolute
       5 nsec   decreasing diuron        -1.78    -2.15     -1.55     0.01 absolute
       6 nsec   increasing diuron        NA       NA        NA        0.01 absolute
       7 nsec   decreasing hexazinone    -0.984   -1.89     -0.616    0.01 absolute
       8 nsec   increasing hexazinone    NA       NA        NA        0.01 absolute
       9 nsec   decreasing irgarol       -2.07    -2.26     -1.93     0.01 absolute
      10 nsec   increasing irgarol       NA       NA        NA        0.01 absolute
      11 nsec   decreasing simazine       1.21    -0.111     1.77     0.01 absolute
      12 nsec   increasing simazine      NA       NA        NA        0.01 absolute
      13 nsec   decreasing tebuthiuron    1.22    -0.291     1.69     0.01 absolute
      14 nsec   increasing tebuthiuron   NA       NA        NA        0.01 absolute
         anchor pool  control reference asymptote ecnsec ecnsec.low ecnsec.high
         <chr>  <chr>   <dbl>     <dbl>     <dbl>  <dbl>      <dbl>       <dbl>
       1 model  none    0.685     0.665        NA 0.0300    0.00502      0.0540
       2 model  none    0.685     0.705        NA 0.0616    0.00693      0.110 
       3 model  none    0.623     0.604        NA 0.0300    0.00427      0.0562
       4 model  none    0.623     0.642        NA 0.0527    0.00716      0.0914
       5 model  none    0.698     0.676        NA 0.0322    0.00665      0.0587
       6 model  none    0.698     0.722        NA 0.0765    0.0121       0.129 
       7 model  none    0.678     0.661        NA 0.0256    0.00379      0.0473
       8 model  none    0.678     0.696        NA 0.0551    0.00740      0.0967
       9 model  none    0.670     0.647        NA 0.0344    0.00530      0.0635
      10 model  none    0.670     0.697        NA 0.0809    0.0192       0.132 
      11 model  none    0.683     0.662        NA 0.0313    0.00429      0.0535
      12 model  none    0.683     0.701        NA 0.0553    0.00483      0.107 
      13 model  none    0.708     0.696        NA 0.0171    0.00223      0.0316
      14 model  none    0.708     0.720        NA 0.0431    0.00694      0.0763
         censored excluded
            <dbl>    <dbl>
       1        0        0
       2        1        0
       3        0        0
       4        1        0
       5        0        0
       6        1        0
       7        0        0
       8        1        0
       9        0        0
      10        1        0
      11        0        0
      12        1        0
      13        0        0
      14        1        0

# nsec works for drc using continuous data

    Code
      print(output, width = Inf)
    Output
      # A tibble: 2 x 17
      # Model:    drc
      # Settings: resolution 500 | 1000 bootstrap realisations
        metric direction  estimate conf.low conf.high sig_val type     anchor pool 
        <chr>  <chr>         <dbl>    <dbl>     <dbl>   <dbl> <chr>    <chr>  <chr>
      1 nsec   decreasing     1.18    0.995      1.28    0.01 absolute model  none 
      2 nsec   increasing    NA      NA         NA       0.01 absolute model  none 
        control reference asymptote ecnsec ecnsec.low ecnsec.high censored excluded
          <dbl>     <dbl>     <dbl>  <dbl>      <dbl>       <dbl>    <dbl>    <dbl>
      1   0.897     0.882        NA 0.0169    0.00358      0.0304        0        0
      2   0.897     0.912        NA 0.0165    0.00256      0.0303        1        0

# nsec for drc works for curveid and binomial data

    Code
      print(output, width = Inf)
    Output
      # A tibble: 4 x 18
      # Model:    drc
      # Settings: resolution 500 | 1000 bootstrap realisations
        metric direction  group estimate conf.low conf.high sig_val type     anchor
        <chr>  <chr>      <fct>    <dbl>    <dbl>     <dbl>   <dbl> <chr>    <chr> 
      1 nsec   decreasing 24h       524.     145.      957.    0.01 absolute model 
      2 nsec   increasing 24h        NA       NA        NA     0.01 absolute model 
      3 nsec   decreasing 48h       288.     130.      466.    0.01 absolute model 
      4 nsec   increasing 48h        NA       NA        NA     0.01 absolute model 
        pool  control reference asymptote ecnsec ecnsec.low ecnsec.high censored
        <chr>   <dbl>     <dbl>     <dbl>  <dbl>      <dbl>       <dbl>    <dbl>
      1 none    0.990     0.934        NA 0.0557     0.0129      0.0634        0
      2 none    0.990     0.998        NA 0.836      0.247       0.968         1
      3 none    0.993     0.955        NA 0.0379     0.0112      0.0435        0
      4 none    0.993     0.999        NA 0.857      0.260       0.970         1
        excluded
           <dbl>
      1        0
      2        0
      3        0
      4        0

# nsec for drc throws an error for an increasing function

    Code
      print(output, width = Inf)
    Output
      # A tibble: 4 x 18
      # Model:    drc
      # Settings: resolution 500 | 1000 bootstrap realisations
        metric direction  group estimate conf.low conf.high sig_val type     anchor
        <chr>  <chr>      <fct>    <dbl>    <dbl>     <dbl>   <dbl> <chr>    <chr> 
      1 nsec   decreasing 24h        NA       NA        NA     0.01 absolute model 
      2 nsec   increasing 24h       523.     148.      984.    0.01 absolute model 
      3 nsec   decreasing 48h        NA       NA        NA     0.01 absolute model 
      4 nsec   increasing 48h       271.     129.      451.    0.01 absolute model 
        pool  control reference asymptote ecnsec ecnsec.low ecnsec.high censored
        <chr>   <dbl>     <dbl>     <dbl>  <dbl>      <dbl>       <dbl>    <dbl>
      1 none  0.0102   0.00157         NA 0.846     0.194        0.969         1
      2 none  0.0102   0.0647          NA 0.0551    0.0142       0.0629        0
      3 none  0.00723  0.000861        NA 0.881     0.361        0.972         1
      4 none  0.00723  0.0406          NA 0.0336    0.00964      0.0393        0
        excluded
           <dbl>
      1        0
      2        0
      3        0
      4        0

# nsec drc additional example 1

    Code
      print(output, width = Inf)
    Output
      # A tibble: 2 x 17
      # Model:    drc
      # Settings: resolution 500 | 1000 bootstrap realisations
        metric direction  estimate conf.low conf.high sig_val type     anchor pool 
        <chr>  <chr>         <dbl>    <dbl>     <dbl>   <dbl> <chr>    <chr>  <chr>
      1 nsec   decreasing    0.390    0.337     0.428    0.01 absolute model  none 
      2 nsec   increasing   NA       NA        NA        0.01 absolute model  none 
        control reference asymptote ecnsec ecnsec.low ecnsec.high censored excluded
          <dbl>     <dbl>     <dbl>  <dbl>      <dbl>       <dbl>    <dbl>    <dbl>
      1   0.679     0.664        NA 0.0220    0.00490      0.0381        0        0
      2   0.679     0.693        NA 0.0203    0.00341      0.0381        1        0

# nsec drc additional example 2

    {
      "type": "list",
      "attributes": {
        "settings": {
          "type": "list",
          "attributes": {
            "names": {
              "type": "character",
              "attributes": {},
              "value": ["source_class", "resolution", "realisation", "n_realisation"]
            }
          },
          "value": [
            {
              "type": "character",
              "attributes": {},
              "value": ["drc"]
            },
            {
              "type": "integer",
              "attributes": {},
              "value": [500]
            },
            {
              "type": "character",
              "attributes": {},
              "value": ["bootstrap"]
            },
            {
              "type": "integer",
              "attributes": {},
              "value": [1000]
            }
          ]
        },
        "names": {
          "type": "character",
          "attributes": {},
          "value": ["metric", "direction", "estimate", "conf.low", "conf.high", "sig_val", "type", "anchor", "pool", "control", "reference", "asymptote", "ecnsec", "ecnsec.low", "ecnsec.high", "censored", "excluded"]
        },
        "row.names": {
          "type": "integer",
          "attributes": {},
          "value": [1, 2]
        },
        "class": {
          "type": "character",
          "attributes": {},
          "value": ["toxval", "tbl_df", "tbl", "data.frame"]
        }
      },
      "value": [
        {
          "type": "character",
          "attributes": {},
          "value": ["nsec", "nsec"]
        },
        {
          "type": "character",
          "attributes": {},
          "value": ["decreasing", "increasing"]
        },
        {
          "type": "double",
          "attributes": {},
          "value": [0.40276666, "NA"]
        },
        {
          "type": "double",
          "attributes": {},
          "value": [0.3385586, "NA"]
        },
        {
          "type": "double",
          "attributes": {},
          "value": [0.44165017, "NA"]
        },
        {
          "type": "double",
          "attributes": {},
          "value": [0.01, 0.01]
        },
        {
          "type": "character",
          "attributes": {},
          "value": ["absolute", "absolute"]
        },
        {
          "type": "character",
          "attributes": {},
          "value": ["model", "model"]
        },
        {
          "type": "character",
          "attributes": {},
          "value": ["none", "none"]
        },
        {
          "type": "double",
          "attributes": {},
          "value": [0.67659694, 0.67659694]
        },
        {
          "type": "double",
          "attributes": {},
          "value": [0.66214718, 0.68938958]
        },
        {
          "type": "double",
          "attributes": {},
          "value": ["NA", "NA"]
        },
        {
          "type": "double",
          "attributes": {},
          "value": [0.02135653, 0.01890732]
        },
        {
          "type": "double",
          "attributes": {},
          "value": [0.00353196, 0.00184813]
        },
        {
          "type": "double",
          "attributes": {},
          "value": [0.0377416, 0.03746524]
        },
        {
          "type": "double",
          "attributes": {},
          "value": [0, 1]
        },
        {
          "type": "double",
          "attributes": {},
          "value": [0, 0]
        }
      ]
    }

# nsec accepts a toxval_pred

    Code
      print(nsec(output), width = Inf)
    Output
      # A tibble: 2 x 17
      # Model:    brmsfit
      # Settings: resolution 500 | 1000 posterior draws
        metric direction  estimate conf.low conf.high sig_val type     anchor pool 
        <chr>  <chr>         <dbl>    <dbl>     <dbl>   <dbl> <chr>    <chr>  <chr>
      1 nsec   decreasing    0.258    0.116      1.28    0.01 absolute model  none 
      2 nsec   increasing   NA       NA         NA       0.01 absolute model  none 
        control reference asymptote ecnsec ecnsec.low ecnsec.high censored excluded
          <dbl>     <dbl>     <dbl>  <dbl>      <dbl>       <dbl>    <dbl>    <dbl>
      1   0.914     0.880        NA 0.0369    0.00606      0.0617        0        0
      2   0.914     0.943        NA 0.339     0.0790       0.503         1        0

# brms grouped nsec with draws has one row per group and direction

    Code
      print(output, width = Inf)
    Output
      # A tibble: 4 x 19
      # Model:    brmsfit
      # Settings: resolution 500 | 1000 posterior draws
        metric direction  group estimate conf.low conf.high sig_val type     anchor
        <chr>  <chr>      <fct>    <dbl>    <dbl>     <dbl>   <dbl> <chr>    <chr> 
      1 nsec   decreasing 1        NA      NA         NA       0.01 absolute model 
      2 nsec   increasing 1         1.05    1.05       1.05    0.01 absolute model 
      3 nsec   decreasing 2         1.05    1.00       1.05    0.01 absolute model 
      4 nsec   increasing 2         1.05    0.942      1.05    0.01 absolute model 
        pool  control reference asymptote ecnsec ecnsec.low ecnsec.high censored
        <chr>   <dbl>     <dbl>     <dbl>  <dbl>      <dbl>       <dbl>    <dbl>
      1 none    0.900     -5.12        NA   6.17      2.45        31.2     1    
      2 none    0.900      4.33        NA   3.37      0.225       24.5     0.999
      3 none    0.921     -1.57        NA   2.69      1.78         7.43    0.954
      4 none    0.921      2.28        NA   1.44      0.128        8.32    0.953
        excluded draws               
           <dbl> <list>              
      1        0 <tibble [1,000 x 3]>
      2        0 <tibble [1,000 x 3]>
      3        0 <tibble [1,000 x 3]>
      4        0 <tibble [1,000 x 3]>
    Code
      output$draws[[1]]
    Output
      # A tibble: 1,000 x 3
         .draw value.draw ecnsec.draw
         <int>      <dbl>       <dbl>
       1     1        Inf       12.8 
       2     2        Inf       14.6 
       3     3        Inf        3.20
       4     4        Inf       NA   
       5     5        Inf       NA   
       6     6        Inf        4.59
       7     7        Inf       NA   
       8     8        Inf       NA   
       9     9        Inf       NA   
      10    10        Inf       NA   
      # i 990 more rows

# nsec drc model has expected structure and shape

    Code
      print(output, width = Inf)
    Output
      # A tibble: 2 x 17
      # Model:    drc
      # Settings: resolution 600 | 1000 bootstrap realisations
        metric direction  estimate conf.low conf.high sig_val type     anchor pool 
        <chr>  <chr>         <dbl>    <dbl>     <dbl>   <dbl> <chr>    <chr>  <chr>
      1 nsec   decreasing     1.12   0.0323      1.25    0.05 absolute model  none 
      2 nsec   increasing    NA     NA          NA       0.05 absolute model  none 
        control reference asymptote ecnsec ecnsec.low ecnsec.high censored excluded
          <dbl>     <dbl>     <dbl>  <dbl>      <dbl>       <dbl>    <dbl>    <dbl>
      1   0.897     0.887        NA 0.0109    0            0.0245        0        0
      2   0.897     0.908        NA 0.0115   -0.00241      0.0252        1        0

