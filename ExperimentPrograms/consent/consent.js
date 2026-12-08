


function nextComponent() {
  if (document.querySelectorAll("input[name=choice]:checked").length > 0){
    if (document.querySelectorAll("input[name=choice]:checked")[0].value == "go") {
      resultsdata = {
        "subID": jatos.studyResultId,
        "consent": document.querySelectorAll("input[name=choice]:checked")[0].value
      };
      jatos.studySessionData.subID = jatos.studyResultId;
      jatos.startNextComponent(resultsdata);
    }else if (document.querySelectorAll("input[name=choice]:checked")[0].value == "stop") {
      resultsdata = {
        "subID": jatos.studyResultId,
        "consent": document.querySelectorAll("input[name=choice]:checked")[0].value
      };
      jatos.submitResultData(resultsdata);
      var alertBox = new AlertBox('#alert-area', {
        closeTime: 15000,
        persistent: false,
        hideCloseButton: false
      });
      var msg = "Thank you for your interest in the study. To stop, please close this window and return the submission.";
      alertBox.show(msg);
    };
  }else{
    var alertBox = new AlertBox('#alert-area', {
      closeTime: 15000,
      persistent: false,
      hideCloseButton: false
    });
    var msg = "Please select an option.";
    alertBox.show(msg);
  }
}

/* alertBox functions
  This is a function that let's a message appear if people have not yet filled in all the questions.
  Note: the code is adapted from https://speckyboy.com/css-js-notification-alert-code/
*/
var AlertBox = function(id, option) {
  this.show = function(msg) {
    var alertArea = document.querySelector(id);
    var alertBox = document.createElement('DIV');
    var alertContent = document.createElement('DIV');
    var alertClose = document.createElement('A');
    var alertClass = this;
    alertContent.classList.add('alert-content');
    alertContent.innerText = msg;
    alertClose.classList.add('alert-close');
    alertClose.setAttribute('href', '#');
    alertBox.classList.add('alert-box');
    alertBox.appendChild(alertContent);
    if (!option.hideCloseButton || typeof option.hideCloseButton === 'undefined') {
      alertBox.appendChild(alertClose);
    }
    alertArea.appendChild(alertBox);
    alertClose.addEventListener('click', function(event) {
      event.preventDefault();
      alertClass.hide(alertBox);
    });
    if (!option.persistent) {
      var alertTimeout = setTimeout(function() {
        alertClass.hide(alertBox);
        clearTimeout(alertTimeout);
      }, option.closeTime);
    }
  };

  this.hide = function(alertBox) {
    alertBox.classList.add('hide');
    var disperseTimeout = setTimeout(function() {
      alertBox.parentNode.removeChild(alertBox);
      clearTimeout(disperseTimeout);
    }, 500);
  };
};
