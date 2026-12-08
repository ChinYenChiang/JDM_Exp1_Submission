var jsPsych = initJsPsych({
  default_iti: 500, // inter trial interval - 500 ms
  show_progress_bar: false,
  // auto_update_progress_bar: true,
  auto_update_progress_bar: false,
  on_finish: () => jatos.startNextComponent(jsPsych.data.get().json()) // this currently only gives data to JATOS on completion, may want to do this trial by trial depending on ethics
  // on_finish: function(data) {
  //   redirect_url = "https://uwapsychology.sona-systems.com/webstudy_credit.aspx?experiment_id=1639&credit_token=127c9dcde6734162a04ab1f8f1e6c863&survey_code=" + stuID
  //   var redirect_fn = function() { return window.location.replace(redirect_url); };
  //   jatos.endStudyAjax(true, "REDIRECTED" + stuID, redirect_fn);
  // }
});

exp_timeline = [];

var progress=0;

jatos.onLoad(() => {
  
  pID = jatos.urlQueryParameters.PROLIFIC_PID;
  console.log('prolificID:' + pID);
  studyResultId = jatos.studyResultId;
  console.log('studyResultID:' + studyResultId);

  var condition = jatos.studySessionData.condition;

  console.log('condition: '+ condition);
  var stepplotPath = [];
  if (condition == "increasTrough") {
    var instructionPlotPath = "PricePatternViolinPlot_IncreasAmplitude.png";

    for (let step = 0; step < 10; step++) {
      stepplotPath.push("PricePatternViolinPlot_increasTrough_Step_" + (step+1) + ".png");
    };
  
  } else if (condition == "decreasTrough") {
    var instructionPlotPath = "PricePatternViolinPlot_DecreasAmplitude.png";
    
    for (let step = 0; step < 10; step++) {
      stepplotPath.push("PricePatternViolinPlot_decreasTrough_Step_" + (step+1) + ".png");
    };
  }
  rocketPath = "ImageMaterials/rocket.gif";
  piggyBankPath = "ImageMaterials/piggy-bank.gif";
  hourglassPath = "ImageMaterials/hourglass.gif";

  console.log(instructionPlotPath);

  seqs = jsPsych.randomization.repeat(allseqs[condition], 1); // shuffle order

  nTrials = seqs.length;

  nSteps = Object.keys(seqs[0].priceList).length;

  let acceptancePrice = [];

  // Preload images
  var preload = {
    type: jsPsychPreload,
    images: [instructionPlotPath, rocketPath, piggyBankPath, hourglassPath, ...stepplotPath],
    on_start: function() {
        document.getElementById('preload-message').style.display = 'block';
    },
    on_finish: function() {
        document.getElementById('preload-message').style.display = 'none';
    }
  };

  // console.log(seqs);
  
  for (let trial=0; trial<nTrials; trial++){
    const resList = [];
    const rtList = [];
    const trialPriceList = [];
    let problem_id = seqs[trial].problem_id[0];
    var trial_start = {
      type: jsPsychHtmlKeyboardResponse,
      stimulus: '<p>This is round: ' + (trial+1) + '</p>',
      choices: "NO_KEYS",
      trial_duration: 3000,
      data: {
        problem_id: problem_id,
        trial_number: trial+1,
        studyResultId: studyResultId
      }
    };

    var step_stim = [];
    for (let step = 0; step < nSteps; step++) {
      step_stim.push({
        stimulus: function(){
          var price = seqs[trial].priceList[step].toFixed(2);
          return '<p><img src="' + stepplotPath[step] + '" alt="Step Image" style="width: 500px; height: 400px;"></p>' + '<p>Current Price: </p><div class="price">$' + price + '</div>';
        },
        data:{
          problem_id: problem_id,
          current_price: seqs[trial].priceList[step].toFixed(2),
          current_step: step,
          trial_number: trial+1,
          studyResultId: studyResultId
        }
      });
    };

    // console.log(step_stim);

    var trial_block = {
      type: jsPsychHtmlKeyboardResponse,
      trial_duration: 300000,
      choices: function(){
        var currentStep = jsPsych.data.get().last(1).values()[0].current_step;
        if (isNaN(currentStep)) {
          var currentStep = 1;
        } else {
          currentStep += 2;
        }
        if (currentStep < nSteps) {
          return ['c', 'b'];
        } else {
          return ['b'];
        }
      },
      prompt: function() {
        var currentStep = jsPsych.data.get().last(1).values()[0].current_step;
        if (isNaN(currentStep)) {
          var currentStep = 1;
        } else {
          currentStep += 2;
        }
        if (currentStep < nSteps) {
          return '<p>Press "b" to Buy. Press "c" to continue to the next week.</p>' + 
          '<p>(Week: ' + currentStep + ')</p>';
        } else {
          return '<p>This is the last week, you have no choice but to buy, so press "b" to buy.</p>' +
          '<p>(Week: ' + currentStep + ').</p>';
        }
      },
      on_finish: function(data) {
        resList.push(data.response);
        rtList.push(data.rt);
        trialPriceList.push(data.current_price);
        if (jsPsych.pluginAPI.compareKeys(data.response, 'b')) {
          jsPsych.abortCurrentTimeline();
        }
      },
      timeline: step_stim
    };

    // you would push on a feedback screen here if that is what we end up doing

    var trial_feedback = {
      type: jsPsychHtmlKeyboardResponse,
      trial_duration: 3000,
      choices: "NO_KEYS",
      stimulus: function(){
        var currentPrice = parseFloat(jsPsych.data.get().last(1).values()[0].current_price);
        var currentStep = jsPsych.data.get().last(1).values()[0].current_step + 1;
        var feedback = '<p>You bought the ticket for $ ' +currentPrice+ ', at week: '  + currentStep + '</p>';
        acceptancePrice.push(currentPrice);
        console.log(acceptancePrice);
        return feedback;
      },
      data:{
          problem_id: problem_id,
          trial_number: trial+1,
          rtList: rtList,
          resList: resList,
          trialPriceList: trialPriceList,
          studyResultId: studyResultId
        },
      on_finish: function(data) {
        var progressTracker = {};
        if (typeof pID !== 'undefined') {
          progressKey = pID; // When using Prolific, we can use Prolific ID as key
          console.log("pID detected");
        } else {
          progressKey = studyResultId // When using JATOS only, we can use Study Result ID as key
          console.log("pID not detected, use JATOS study result ID instead.")
        }
        progressTracker[progressKey] = data.trial_number;
        console.log("Current progress: ", progressTracker[progressKey]);

        jatos.batchSession.add("/progress/"+progressKey, progressTracker[progressKey])
          .then(() => console.log("Session Progress updated", progressTracker))
      }

    }

    exp_timeline.push([trial_start, trial_block, trial_feedback]);
  }

  // example instructions. if we want practice trials it might be easier to put instructions in separate JATOS
  // component and use same code for practice and real task
  // we also might put in debriefing here, or in separate JATOS component
  var instructions = {
  type: jsPsychInstructions,
  pages: [
    `<img src=${rocketPath} alt="Animated Icon" style="width: 100px; height: 100px;">
    <p>Welcome to the experiment!</p>
    <p>In 2120, moon tourism has become a popular choice for vacations. </p>
    <p>The price of a flight to the moon goes up and down over time due to various factors, just like air flight tickets.</p>
    <p>In this experiment, you will complete ${nTrials} rounds, and you will be looking to buy a cheap space flight ticket for your moon vacation in each round. </p>
    <p>You've promised to traveling to meet your friend, so you must buy a ticket; your task is to buy at a low price.</p>`,
    
    `<img src=${piggyBankPath} alt="Animated Icon" style="width: 100px; height: 100px;">
    <p>In each round, you will have ${nSteps} weeks within which to purchase your ticket. </p>
    <p>Each week, you will be shown the current price of the ticket for that week. </p>
    <p>Based on the displayed price, you will need to decide whether to press 'b' to book the ticket (and purchase it at the displayed price) or press 'c' to continue searching for a good price.</p>
    <p>You will decide whether to book or continue each week. </p> 
    <p>You won't be able to go back to earlier prices, so you will give up on the current price if you choose to continue searching.</p>`, // emphasize that they can't go back 

    `<img src=${hourglassPath} alt="Animated Icon" style="width: 100px; height: 100px;">
    <p>The round ends when you book the ticket.</p>
    <p>If you haven't booked by week ${nSteps} (i.e., just before you need to travel), you'll be required to buy your ticket at the current price.</p>
    <p>At the end of each round, you will be shown feedback on the dollar amount you spent on the space flight ticket and the week you decided to book it.</p>
    <p>Please use the feedback from each round to try and minimize the cost of the space flight tickets in following rounds.</p>`,

    `<p>Pay attention to the following charts because they provide relevant information regarding your chance of getting a ticket at an optimal price.</p>
    <p>The chart below is a "violin plot", which shows the price trends of the space flight ticket.</p>
    <img src= ${instructionPlotPath} alt="Description of the image" style="width: 500px; height: 400px;">
    <p>The horizontal axis shows the weeks, and the vertical axis represents the ticket price.</p>
    <p>Each "violin" shape at a specific week shows the range of possible prices and how likely it is to see those prices in that week.</p>`,

    `<img src= ${instructionPlotPath} alt="Description of the image" style="width: 500px; height: 400px;">
    <p>The height of the violin shows the spread of possible prices—the taller the violin, the less predictable the price is.</p>
    <p>The width of the violin at any price shows how likely you are to see that price in that week. A wider section means that price is more likely.</p>
    <p>The black dot in the middle of each violin marks the average price for that week. This is the price you are most likely to see.</p>
    <p>It is more likely to see prices closer to the average, while prices further away from the average are less likely.</p>`,

    `<img src= ${instructionPlotPath} alt="Description of the image" style="width: 500px; height: 400px;">
    <p>The price trends are the same across all rounds. The same chart will be shown every week, with the current week's violin highlighted in yellow. </p>
    <p>Use this information to help decide when to buy your ticket and save money by purchasing at a low price.</p>`,

    `<p>Please review the instructions if you need to. Otherwise, select next to continue on to the experimental task.</p>
    <img src=${rocketPath} alt="Animated Icon" style="width: 100px; height: 100px;">`
    ],
    show_clickable_nav: true,
    css_classes: ['instructions']
  };
  
  // Thank you page
  var thank_you_page = {
    type: jsPsychHtmlKeyboardResponse,
    stimulus: function(){
      console.log('Acceptance Prices:', acceptancePrice);
      var averageCost = acceptancePrice.reduce((a,b) => a + b, 0) / acceptancePrice.length;
      averageCost = averageCost.toFixed(2); // round to 2 decimal

      // updating currCondition in Batch Session Data
      // jatos.batchSession.set("currCondition", condition)
      // .then(() => {
      //   jatos.startNextComponent()
      // })
      // .catch(() => console.log("Batch Session synchronization failed"));

      return `<p>Thank you for participating in the experiment!</p>
      <p>On average, you paid $ ${averageCost} for a ticket to the moon. Nice work!</p>
      <p>The experiment procedure is almost finished. The window will automatically redirect to the debrief page in 20 seconds.</p>
      <p>Please do not close the window.</p>
      <p><a href="https://www.flaticon.com/free-animated-icons/spaceship" title="spaceship animated icons">Spaceship animated icons created by Freepik - Flaticon</a></p>
      <p><a href="https://www.flaticon.com/free-animated-icons/piggy-bank" title="piggy bank animated icons">Piggy bank animated icons created by Freepik - Flaticon</a></p>
      <p><a href="https://www.flaticon.com/free-animated-icons/hourglass" title="hourglass animated icons">Hourglass animated icons created by Freepik - Flaticon</a></p>`
    },
    choices: "NO_KEYS",
    trial_duration: 20000
  };
  exp_timeline.push(thank_you_page);

  jsPsych.run([preload, instructions, exp_timeline]);

});